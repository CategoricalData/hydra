<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.json.roundtrip

Generated from the kernel test module `hydra.core.test.json.roundtrip` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/json/roundtrip.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.coders as coders
import hydra.core.json.decode as decode
import hydra.core.json.encode as encode
import hydra.core.json.model as json.model
import hydra.core.json.writer as writer
import hydra.core.lib.eithers as eithers
import hydra.core.lib.equality as equality
import hydra.core.lib.logic as logic
import hydra.core.lib.maps as maps
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
```

## JSON round-trip

### literal types

#### boolean true

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`boolean`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`boolean`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`boolean`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`boolean`}})
        model.Term{literal = model.Literal{boolean = true}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`boolean`}}
        model.Term{literal = model.Literal{boolean = true}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`boolean`}}
      model.Term{literal = model.Literal{boolean = true}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{boolean = true}}
```

#### boolean false

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`boolean`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`boolean`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`boolean`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`boolean`}})
        model.Term{literal = model.Literal{boolean = false}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`boolean`}}
        model.Term{literal = model.Literal{boolean = false}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`boolean`}}
      model.Term{literal = model.Literal{boolean = false}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{boolean = false}}
```

#### int8 positive

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}}
```

#### int8 negative

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -17:int8}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -17:int8}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -17:int8}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -17:int8}}}
```

#### int16

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}}
```

#### int32

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100000:int32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100000:int32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100000:int32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100000:int32}}}
```

#### uint8

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 200:uint8}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 200:uint8}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 200:uint8}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 200:uint8}}}
```

#### uint16

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 50000:uint16}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 50000:uint16}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 50000:uint16}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 50000:uint16}}}
```

#### uint32

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4000000000:uint32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4000000000:uint32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4000000000:uint32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4000000000:uint32}}}
```

#### int64

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000000:int64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000000:int64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000000:int64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000000:int64}}}
```

#### float32

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.5:float32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.5:float32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.5:float32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = 1.5:float32}}}
```

#### float64

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14159:float64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14159:float64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14159:float64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = 3.14159:float64}}}
```

#### float32 NaN

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = NaN:float32}}}
```

#### float32 positive infinity

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = Infinity:float32}}}
```

#### float32 negative infinity

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = -Infinity:float32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = -Infinity:float32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float32 = -Infinity:float32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -Infinity:float32}}}
```

#### float32 negative zero

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = -0.0:float32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float32 = -0.0:float32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float32`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float32 = -0.0:float32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float32 = -0.0:float32}}}
```

#### float64 NaN

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = NaN:float64}}}
```

#### float64 positive infinity

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = Infinity:float64}}}
```

#### float64 negative infinity

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -Infinity:float64}}}
```

#### float64 negative zero

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}})
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
        model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}
      model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{float = model.FloatValue{float64 = -0.0:float64}}}
```

#### string simple

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`string`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`string`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{literal = model.Literal{string = "hello"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{literal = model.Literal{string = "hello"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{literal = model.Literal{string = "hello"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{string = "hello"}}
```

#### string empty

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`string`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`string`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{literal = model.Literal{string = ""}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{literal = model.Literal{string = ""}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{literal = model.Literal{string = ""}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{string = ""}}
```

#### string with spaces

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`string`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`string`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{literal = model.Literal{string = "hello world"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{literal = model.Literal{string = "hello world"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{literal = model.Literal{string = "hello world"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{string = "hello world"}}
```

### decimal precision

#### decimal zero

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`decimal`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`decimal`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}})
        model.Term{literal = model.Literal{decimal = 0}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`decimal`}}
        model.Term{literal = model.Literal{decimal = 0}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`decimal`}}
      model.Term{literal = model.Literal{decimal = 0}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{decimal = 0}}
```

#### decimal whole

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`decimal`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`decimal`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}})
        model.Term{literal = model.Literal{decimal = 42}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`decimal`}}
        model.Term{literal = model.Literal{decimal = 42}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`decimal`}}
      model.Term{literal = model.Literal{decimal = 42}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{decimal = 42}}
```

#### decimal negative whole

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`decimal`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`decimal`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}})
        model.Term{literal = model.Literal{decimal = -17}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`decimal`}}
        model.Term{literal = model.Literal{decimal = -17}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`decimal`}}
      model.Term{literal = model.Literal{decimal = -17}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{decimal = -17}}
```

#### decimal fraction

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`decimal`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`decimal`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}})
        model.Term{literal = model.Literal{decimal = 3.14}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`decimal`}}
        model.Term{literal = model.Literal{decimal = 3.14}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`decimal`}}
      model.Term{literal = model.Literal{decimal = 3.14}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{decimal = 3.14}}
```

#### decimal negative fraction

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`decimal`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`decimal`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}})
        model.Term{literal = model.Literal{decimal = -2.5}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`decimal`}}
        model.Term{literal = model.Literal{decimal = -2.5}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`decimal`}}
      model.Term{literal = model.Literal{decimal = -2.5}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{decimal = -2.5}}
```

#### decimal tiny exponent

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`decimal`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`decimal`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}})
        model.Term{literal = model.Literal{decimal = 1.0e-20}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`decimal`}}
        model.Term{literal = model.Literal{decimal = 1.0e-20}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`decimal`}}
      model.Term{literal = model.Literal{decimal = 1.0e-20}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{decimal = 1.0e-20}}
```

#### decimal huge exponent

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`decimal`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`decimal`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`decimal`}})
        model.Term{literal = model.Literal{decimal = 100000000000000000000}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`decimal`}}
        model.Term{literal = model.Literal{decimal = 100000000000000000000}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`decimal`}}
      model.Term{literal = model.Literal{decimal = 100000000000000000000}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{decimal = 100000000000000000000}}
```

### collection types

#### list of integers

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
        model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### list of strings

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{list = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{
          list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{
        list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "a"}}, model.Term{literal = model.Literal{string = "b"}}]}
```

#### empty list

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
        model.Term{list = []⟨model.Term⟩})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
        model.Term{list = []⟨model.Term⟩}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
      model.Term{list = []⟨model.Term⟩})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{list = []⟨model.Term⟩}
```

#### nested list

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  list = model.Type{
                    list = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                list = model.Type{
                  list = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            list = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          list = [
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
            model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{list = model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        list = [
          model.Term{
            list = [
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
          model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
      model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]}
```

#### set of strings

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{set = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{
          set = set{
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{
          set = set{
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{
        set = set{
          model.Term{literal = model.Literal{string = "a"}},
          model.Term{literal = model.Literal{string = "b"}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    set = set{
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}}}}
```

#### empty set

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
        model.Term{set = set{}⟨model.Term⟩})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
        model.Term{set = set{}⟨model.Term⟩}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
      model.Term{set = set{}⟨model.Term⟩})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{set = set{}⟨model.Term⟩}
```

### optional types

#### optional string with value

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{optional = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}
```

#### optional string nothing

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{optional = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{optional = none⟨model.Term⟩})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{optional = none⟨model.Term⟩}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{optional = none⟨model.Term⟩})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### optional int with value

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                optional = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            optional = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
        model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
        model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
      model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}}
```

#### nested optional: nothing

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}})
        model.Term{optional = none⟨model.Term⟩})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
        model.Term{optional = none⟨model.Term⟩}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
      model.Term{optional = none⟨model.Term⟩})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### nested optional: just nothing

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}})
        model.Term{optional = given model.Term{optional = none⟨model.Term⟩}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
        model.Term{optional = given model.Term{optional = none⟨model.Term⟩}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
      model.Term{optional = given model.Term{optional = none⟨model.Term⟩}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{optional = given model.Term{optional = none⟨model.Term⟩}}
```

#### nested optional: just just value

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}})
        model.Term{optional = given model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
        model.Term{optional = given model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{optional = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}
      model.Term{optional = given model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{optional = given model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}}}
```

### record types

#### record with required fields

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  record = [
                    model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{
                      name = model.Name{"age"},
                      type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                record = [
                  model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{
                    name = model.Name{"age"},
                    type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"age"},
                type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"age"},
                type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]})
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          record = [
            model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{
              name = model.Name{"age"},
              type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]}
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        record = [
          model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{
            name = model.Name{"age"},
            type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}]}
      model.Term{
        record = model.Record{
          typeName = model.Name{"test"},
          fields = [
            model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
            model.Field{
              name = model.Name{"age"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"test"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
        model.Field{
          name = model.Name{"age"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
```

#### record with optional field present

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  record = [
                    model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{
                      name = model.Name{"email"},
                      type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                record = [
                  model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{
                    name = model.Name{"email"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"email"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"email"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]})
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{
                name = model.Name{"email"},
                term = model.Term{optional = given model.Term{literal = model.Literal{string = "alice@example.com"}}}}]}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          record = [
            model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{
              name = model.Name{"email"},
              type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{
                name = model.Name{"email"},
                term = model.Term{optional = given model.Term{literal = model.Literal{string = "alice@example.com"}}}}]}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        record = [
          model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{
            name = model.Name{"email"},
            type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
      model.Term{
        record = model.Record{
          typeName = model.Name{"test"},
          fields = [
            model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
            model.Field{
              name = model.Name{"email"},
              term = model.Term{optional = given model.Term{literal = model.Literal{string = "alice@example.com"}}}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"test"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
        model.Field{
          name = model.Name{"email"},
          term = model.Term{optional = given model.Term{literal = model.Literal{string = "alice@example.com"}}}}]}}
```

#### record with optional field absent

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  record = [
                    model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{
                      name = model.Name{"email"},
                      type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                record = [
                  model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{
                    name = model.Name{"email"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"email"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"email"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]})
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}}]}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          record = [
            model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{
              name = model.Name{"email"},
              type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
              model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}}]}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        record = [
          model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{
            name = model.Name{"email"},
            type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}
      model.Term{
        record = model.Record{
          typeName = model.Name{"test"},
          fields = [
            model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
            model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"test"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
        model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}}]}}
```

#### record with mixed optional fields

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  record = [
                    model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{
                      name = model.Name{"email"},
                      type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
                    model.FieldType{
                      name = model.Name{"age"},
                      type = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                record = [
                  model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{
                    name = model.Name{"email"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
                  model.FieldType{
                    name = model.Name{"age"},
                    type = model.Type{
                      optional = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"email"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"age"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"email"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"age"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}]})
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
              model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 25:int32}}}}}]}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          record = [
            model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{
              name = model.Name{"email"},
              type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
            model.FieldType{
              name = model.Name{"age"},
              type = model.Type{
                optional = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}}]}
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
              model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}},
              model.Field{
                name = model.Name{"age"},
                term = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 25:int32}}}}}]}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        record = [
          model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{
            name = model.Name{"email"},
            type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
          model.FieldType{
            name = model.Name{"age"},
            type = model.Type{
              optional = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}]}
      model.Term{
        record = model.Record{
          typeName = model.Name{"test"},
          fields = [
            model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
            model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}},
            model.Field{
              name = model.Name{"age"},
              term = model.Term{
                optional = given model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 25:int32}}}}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"test"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
        model.Field{name = model.Name{"email"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{
          name = model.Name{"age"},
          term = model.Term{
            optional = given model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 25:int32}}}}}]}}
```

#### record with nested optional field

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  record = [
                    model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{
                      name = model.Name{"value"},
                      type = model.Type{
                        optional = model.Type{
                          optional = model.Type{
                            literal = model.LiteralType{
                              integer = model.IntegerType{
                                `int32`}}}}}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                record = [
                  model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{
                    name = model.Name{"value"},
                    type = model.Type{
                      optional = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            integer = model.IntegerType{
                              `int32`}}}}}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "test"}}},
              model.Field{
                name = model.Name{"value"},
                term = model.Term{
                  optional = given model.Term{
                      optional = given model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 42:int32}}}}}}]}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          record = [
            model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{
              name = model.Name{"value"},
              type = model.Type{
                optional = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}}]}
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "test"}}},
              model.Field{
                name = model.Name{"value"},
                term = model.Term{
                  optional = given model.Term{
                      optional = given model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 42:int32}}}}}}]}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        record = [
          model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{
            name = model.Name{"value"},
            type = model.Type{
              optional = model.Type{
                optional = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}}}]}
      model.Term{
        record = model.Record{
          typeName = model.Name{"test"},
          fields = [
            model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "test"}}},
            model.Field{
              name = model.Name{"value"},
              term = model.Term{
                optional = given model.Term{
                    optional = given model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 42:int32}}}}}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"test"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "test"}}},
        model.Field{
          name = model.Name{"value"},
          term = model.Term{
            optional = given model.Term{
                optional = given model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 42:int32}}}}}}]}}
```

### parametric types

#### type application of a polymorphic record

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                (maps.fromList⟨model.Name⟩⟨model.Type⟩
                  [
                    (
                      model.Name{"Relationship"},
                      model.Type{
                        forall = model.ForallType{
                          parameter = model.Name{"a"},
                          body = model.Type{
                            record = [
                              model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                              model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
                true
                model.Name{"test"}
                model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      variable = model.Name{"Relationship"}},
                    argument = model.Type{
                      literal = model.LiteralType{
                        `string`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              (maps.fromList⟨model.Name⟩⟨model.Type⟩
                [
                  (
                    model.Name{"Relationship"},
                    model.Type{
                      forall = model.ForallType{
                        parameter = model.Name{"a"},
                        body = model.Type{
                          record = [
                            model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                            model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
              true
              model.Name{"test"}
              model.Type{
                application = model.ApplicationType{
                  function = model.Type{
                    variable = model.Name{"Relationship"}},
                  argument = model.Type{
                    literal = model.LiteralType{
                      `string`}}}}
              json)))
        (decode.fromJson
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [
              (
                model.Name{"Relationship"},
                model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"a"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                        model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"Relationship"}},
              argument = model.Type{
                literal = model.LiteralType{
                  `string`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [
              (
                model.Name{"Relationship"},
                model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"a"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                        model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            application = model.ApplicationType{
              function = model.Type{variable = model.Name{"Relationship"}},
              argument = model.Type{literal = model.LiteralType{`string`}}}})
        model.Term{
          record = model.Record{
            typeName = model.Name{"Relationship"},
            fields = [
              model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId"}}},
              model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}})
      (encode.toJson
        (maps.fromList⟨model.Name⟩⟨model.Type⟩
          [
            (
              model.Name{"Relationship"},
              model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"a"},
                  body = model.Type{
                    record = [
                      model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                      model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
        true
        model.Name{"test"}
        model.Type{
          application = model.ApplicationType{
            function = model.Type{variable = model.Name{"Relationship"}},
            argument = model.Type{literal = model.LiteralType{`string`}}}}
        model.Term{
          record = model.Record{
            typeName = model.Name{"Relationship"},
            fields = [
              model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId"}}},
              model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}}))
    (encode.toJson
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (
            model.Name{"Relationship"},
            model.Type{
              forall = model.ForallType{
                parameter = model.Name{"a"},
                body = model.Type{
                  record = [
                    model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                    model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
      true
      model.Name{"test"}
      model.Type{
        application = model.ApplicationType{
          function = model.Type{variable = model.Name{"Relationship"}},
          argument = model.Type{literal = model.LiteralType{`string`}}}}
      model.Term{
        record = model.Record{
          typeName = model.Name{"Relationship"},
          fields = [
            model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId"}}},
            model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Relationship"},
      fields = [
        model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId"}}},
        model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}}
```

#### list of a type application

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                (maps.fromList⟨model.Name⟩⟨model.Type⟩
                  [
                    (
                      model.Name{"Relationship"},
                      model.Type{
                        forall = model.ForallType{
                          parameter = model.Name{"a"},
                          body = model.Type{
                            record = [
                              model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                              model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
                true
                model.Name{"test"}
                model.Type{
                  list = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"Relationship"}},
                      argument = model.Type{
                        literal = model.LiteralType{
                          `string`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              (maps.fromList⟨model.Name⟩⟨model.Type⟩
                [
                  (
                    model.Name{"Relationship"},
                    model.Type{
                      forall = model.ForallType{
                        parameter = model.Name{"a"},
                        body = model.Type{
                          record = [
                            model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                            model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
              true
              model.Name{"test"}
              model.Type{
                list = model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      variable = model.Name{"Relationship"}},
                    argument = model.Type{
                      literal = model.LiteralType{
                        `string`}}}}}
              json)))
        (decode.fromJson
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [
              (
                model.Name{"Relationship"},
                model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"a"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                        model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            list = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = model.Name{"Relationship"}},
                argument = model.Type{
                  literal = model.LiteralType{
                    `string`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [
              (
                model.Name{"Relationship"},
                model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"a"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                        model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            list = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = model.Name{"Relationship"}},
                argument = model.Type{
                  literal = model.LiteralType{
                    `string`}}}}})
        model.Term{
          list = [
            model.Term{
              record = model.Record{
                typeName = model.Name{"Relationship"},
                fields = [
                  model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId1"}}},
                  model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}},
            model.Term{
              record = model.Record{
                typeName = model.Name{"Relationship"},
                fields = [
                  model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId2"}}},
                  model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "cites"}}}]}}]})
      (encode.toJson
        (maps.fromList⟨model.Name⟩⟨model.Type⟩
          [
            (
              model.Name{"Relationship"},
              model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"a"},
                  body = model.Type{
                    record = [
                      model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                      model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
        true
        model.Name{"test"}
        model.Type{
          list = model.Type{
            application = model.ApplicationType{
              function = model.Type{
                variable = model.Name{"Relationship"}},
              argument = model.Type{
                literal = model.LiteralType{
                  `string`}}}}}
        model.Term{
          list = [
            model.Term{
              record = model.Record{
                typeName = model.Name{"Relationship"},
                fields = [
                  model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId1"}}},
                  model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}},
            model.Term{
              record = model.Record{
                typeName = model.Name{"Relationship"},
                fields = [
                  model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId2"}}},
                  model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "cites"}}}]}}]}))
    (encode.toJson
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (
            model.Name{"Relationship"},
            model.Type{
              forall = model.ForallType{
                parameter = model.Name{"a"},
                body = model.Type{
                  record = [
                    model.FieldType{name = model.Name{"target"}, type = model.Type{variable = model.Name{"a"}}},
                    model.FieldType{name = model.Name{"note"}, type = model.Type{literal = model.LiteralType{`string`}}}]}}})⟨model.Name⟩⟨model.Type⟩])
      true
      model.Name{"test"}
      model.Type{
        list = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              variable = model.Name{"Relationship"}},
            argument = model.Type{
              literal = model.LiteralType{
                `string`}}}}}
      model.Term{
        list = [
          model.Term{
            record = model.Record{
              typeName = model.Name{"Relationship"},
              fields = [
                model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId1"}}},
                model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}},
          model.Term{
            record = model.Record{
              typeName = model.Name{"Relationship"},
              fields = [
                model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId2"}}},
                model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "cites"}}}]}}]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        record = model.Record{
          typeName = model.Name{"Relationship"},
          fields = [
            model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId1"}}},
            model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "authored by"}}}]}},
      model.Term{
        record = model.Record{
          typeName = model.Name{"Relationship"},
          fields = [
            model.Field{name = model.Name{"target"}, term = model.Term{literal = model.Literal{string = "example.AtomId2"}}},
            model.Field{name = model.Name{"note"}, term = model.Term{literal = model.Literal{string = "cites"}}}]}}]}
```

#### wrapper over a type application of a polymorphic record

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                (maps.fromList⟨model.Name⟩⟨model.Type⟩
                  [
                    (
                      model.Name{"Measurement"},
                      model.Type{
                        forall = model.ForallType{
                          parameter = model.Name{"u"},
                          body = model.Type{
                            record = [
                              model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                              model.FieldType{
                                name = model.Name{"value"},
                                type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                              model.FieldType{
                                name = model.Name{"error"},
                                type = model.Type{
                                  optional = model.Type{
                                    literal = model.LiteralType{
                                      float = model.FloatType{
                                        `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
                    (
                      model.Name{"TimeUnit"},
                      model.Type{
                        union = [
                          model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                          model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
                    (
                      model.Name{"Duration"},
                      model.Type{
                        wrap = model.Type{
                          application = model.ApplicationType{
                            function = model.Type{
                              variable = model.Name{"Measurement"}},
                            argument = model.Type{
                              variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
                    (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
                true
                model.Name{"test"}
                model.Type{variable = model.Name{"Offset"}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              (maps.fromList⟨model.Name⟩⟨model.Type⟩
                [
                  (
                    model.Name{"Measurement"},
                    model.Type{
                      forall = model.ForallType{
                        parameter = model.Name{"u"},
                        body = model.Type{
                          record = [
                            model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                            model.FieldType{
                              name = model.Name{"value"},
                              type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                            model.FieldType{
                              name = model.Name{"error"},
                              type = model.Type{
                                optional = model.Type{
                                  literal = model.LiteralType{
                                    float = model.FloatType{
                                      `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
                  (
                    model.Name{"TimeUnit"},
                    model.Type{
                      union = [
                        model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                        model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
                  (
                    model.Name{"Duration"},
                    model.Type{
                      wrap = model.Type{
                        application = model.ApplicationType{
                          function = model.Type{
                            variable = model.Name{"Measurement"}},
                          argument = model.Type{
                            variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
                  (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
              true
              model.Name{"test"}
              model.Type{variable = model.Name{"Offset"}}
              json)))
        (decode.fromJson
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [
              (
                model.Name{"Measurement"},
                model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"u"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                        model.FieldType{
                          name = model.Name{"value"},
                          type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                        model.FieldType{
                          name = model.Name{"error"},
                          type = model.Type{
                            optional = model.Type{
                              literal = model.LiteralType{
                                float = model.FloatType{
                                  `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
              (
                model.Name{"TimeUnit"},
                model.Type{
                  union = [
                    model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                    model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
              (
                model.Name{"Duration"},
                model.Type{
                  wrap = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"Measurement"}},
                      argument = model.Type{
                        variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
              (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{variable = model.Name{"Offset"}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [
              (
                model.Name{"Measurement"},
                model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"u"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                        model.FieldType{
                          name = model.Name{"value"},
                          type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                        model.FieldType{
                          name = model.Name{"error"},
                          type = model.Type{
                            optional = model.Type{
                              literal = model.LiteralType{
                                float = model.FloatType{
                                  `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
              (
                model.Name{"TimeUnit"},
                model.Type{
                  union = [
                    model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                    model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
              (
                model.Name{"Duration"},
                model.Type{
                  wrap = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"Measurement"}},
                      argument = model.Type{
                        variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
              (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{variable = model.Name{"Offset"}})
        model.Term{
          wrap = model.WrappedTerm{
            typeName = model.Name{"Offset"},
            body = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"Duration"},
                body = model.Term{
                  record = model.Record{
                    typeName = model.Name{"Measurement"},
                    fields = [
                      model.Field{
                        name = model.Name{"unit"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"TimeUnit"},
                            field = model.Field{
                              name = model.Name{"second"},
                              term = model.Term{`unit`}}}}},
                      model.Field{
                        name = model.Name{"value"},
                        term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                      model.Field{name = model.Name{"error"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}}})
      (encode.toJson
        (maps.fromList⟨model.Name⟩⟨model.Type⟩
          [
            (
              model.Name{"Measurement"},
              model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"u"},
                  body = model.Type{
                    record = [
                      model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                      model.FieldType{
                        name = model.Name{"value"},
                        type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                      model.FieldType{
                        name = model.Name{"error"},
                        type = model.Type{
                          optional = model.Type{
                            literal = model.LiteralType{
                              float = model.FloatType{
                                `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
            (
              model.Name{"TimeUnit"},
              model.Type{
                union = [
                  model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                  model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
            (
              model.Name{"Duration"},
              model.Type{
                wrap = model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      variable = model.Name{"Measurement"}},
                    argument = model.Type{
                      variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
            (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
        true
        model.Name{"test"}
        model.Type{variable = model.Name{"Offset"}}
        model.Term{
          wrap = model.WrappedTerm{
            typeName = model.Name{"Offset"},
            body = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"Duration"},
                body = model.Term{
                  record = model.Record{
                    typeName = model.Name{"Measurement"},
                    fields = [
                      model.Field{
                        name = model.Name{"unit"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"TimeUnit"},
                            field = model.Field{
                              name = model.Name{"second"},
                              term = model.Term{`unit`}}}}},
                      model.Field{
                        name = model.Name{"value"},
                        term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                      model.Field{name = model.Name{"error"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}}}))
    (encode.toJson
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (
            model.Name{"Measurement"},
            model.Type{
              forall = model.ForallType{
                parameter = model.Name{"u"},
                body = model.Type{
                  record = [
                    model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                    model.FieldType{
                      name = model.Name{"value"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                    model.FieldType{
                      name = model.Name{"error"},
                      type = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            float = model.FloatType{
                              `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"TimeUnit"},
            model.Type{
              union = [
                model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"Duration"},
            model.Type{
              wrap = model.Type{
                application = model.ApplicationType{
                  function = model.Type{
                    variable = model.Name{"Measurement"}},
                  argument = model.Type{
                    variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
          (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
      true
      model.Name{"test"}
      model.Type{variable = model.Name{"Offset"}}
      model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"Offset"},
          body = model.Term{
            wrap = model.WrappedTerm{
              typeName = model.Name{"Duration"},
              body = model.Term{
                record = model.Record{
                  typeName = model.Name{"Measurement"},
                  fields = [
                    model.Field{
                      name = model.Name{"unit"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"TimeUnit"},
                          field = model.Field{
                            name = model.Name{"second"},
                            term = model.Term{`unit`}}}}},
                    model.Field{
                      name = model.Name{"value"},
                      term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                    model.Field{name = model.Name{"error"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"Offset"},
      body = model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"Duration"},
          body = model.Term{
            record = model.Record{
              typeName = model.Name{"Measurement"},
              fields = [
                model.Field{
                  name = model.Name{"unit"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"TimeUnit"},
                      field = model.Field{
                        name = model.Name{"second"},
                        term = model.Term{`unit`}}}}},
                model.Field{
                  name = model.Name{"value"},
                  term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                model.Field{name = model.Name{"error"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}}}
```

#### decode a wrapper over a type application of a polymorphic record

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            (maps.fromList⟨model.Name⟩⟨model.Type⟩
              [
                (
                  model.Name{"Measurement"},
                  model.Type{
                    forall = model.ForallType{
                      parameter = model.Name{"u"},
                      body = model.Type{
                        record = [
                          model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                          model.FieldType{
                            name = model.Name{"value"},
                            type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                          model.FieldType{
                            name = model.Name{"error"},
                            type = model.Type{
                              optional = model.Type{
                                literal = model.LiteralType{
                                  float = model.FloatType{
                                    `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
                (
                  model.Name{"TimeUnit"},
                  model.Type{
                    union = [
                      model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                      model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
                (
                  model.Name{"Duration"},
                  model.Type{
                    wrap = model.Type{
                      application = model.ApplicationType{
                        function = model.Type{
                          variable = model.Name{"Measurement"}},
                        argument = model.Type{
                          variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
                (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
            true
            model.Name{"Offset"}
            model.Type{variable = model.Name{"Offset"}})
          json.model.Value{
            object = [
              ("unit", json.model.Value{string = "second"})⟨string⟩⟨json.model.Value⟩,
              ("value", json.model.Value{number = 1.5})⟨string⟩⟨json.model.Value⟩]}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [
              (
                model.Name{"Measurement"},
                model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"u"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                        model.FieldType{
                          name = model.Name{"value"},
                          type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                        model.FieldType{
                          name = model.Name{"error"},
                          type = model.Type{
                            optional = model.Type{
                              literal = model.LiteralType{
                                float = model.FloatType{
                                  `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
              (
                model.Name{"TimeUnit"},
                model.Type{
                  union = [
                    model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                    model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
              (
                model.Name{"Duration"},
                model.Type{
                  wrap = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"Measurement"}},
                      argument = model.Type{
                        variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
              (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"Offset"}
          model.Type{variable = model.Name{"Offset"}}
          json.model.Value{
            object = [
              ("unit", json.model.Value{string = "second"})⟨string⟩⟨json.model.Value⟩,
              ("value", json.model.Value{number = 1.5})⟨string⟩⟨json.model.Value⟩]})))
    (decode.fromJson
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (
            model.Name{"Measurement"},
            model.Type{
              forall = model.ForallType{
                parameter = model.Name{"u"},
                body = model.Type{
                  record = [
                    model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                    model.FieldType{
                      name = model.Name{"value"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                    model.FieldType{
                      name = model.Name{"error"},
                      type = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            float = model.FloatType{
                              `float64`}}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"TimeUnit"},
            model.Type{
              union = [
                model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"Duration"},
            model.Type{
              wrap = model.Type{
                application = model.ApplicationType{
                  function = model.Type{
                    variable = model.Name{"Measurement"}},
                  argument = model.Type{
                    variable = model.Name{"TimeUnit"}}}}})⟨model.Name⟩⟨model.Type⟩,
          (model.Name{"Offset"}, model.Type{wrap = model.Type{variable = model.Name{"Duration"}}})⟨model.Name⟩⟨model.Type⟩])
      true
      model.Name{"Offset"}
      model.Type{variable = model.Name{"Offset"}}
      json.model.Value{
        object = [
          ("unit", json.model.Value{string = "second"})⟨string⟩⟨json.model.Value⟩,
          ("value", json.model.Value{number = 1.5})⟨string⟩⟨json.model.Value⟩]})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"Offset"},
      body = model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"Duration"},
          body = model.Term{
            record = model.Record{
              typeName = model.Name{"Measurement"},
              fields = [
                model.Field{
                  name = model.Name{"unit"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"TimeUnit"},
                      field = model.Field{
                        name = model.Name{"second"},
                        term = model.Term{`unit`}}}}},
                model.Field{
                  name = model.Name{"value"},
                  term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                model.Field{name = model.Name{"error"}, term = model.Term{optional = none⟨model.Term⟩}}]}}}}}}
```

### either types

#### either left

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  either = model.EitherType{
                    left = model.Type{literal = model.LiteralType{`string`}},
                    right = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                either = model.EitherType{
                  left = model.Type{literal = model.LiteralType{`string`}},
                  right = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            either = model.EitherType{
              left = model.Type{literal = model.LiteralType{`string`}},
              right = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            either = model.EitherType{
              left = model.Type{literal = model.LiteralType{`string`}},
              right = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}})
        model.Term{either = (left model.Term{literal = model.Literal{string = "hello"}})⟨model.Term⟩⟨model.Term⟩})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          either = model.EitherType{
            left = model.Type{literal = model.LiteralType{`string`}},
            right = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}
        model.Term{either = (left model.Term{literal = model.Literal{string = "hello"}})⟨model.Term⟩⟨model.Term⟩}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        either = model.EitherType{
          left = model.Type{literal = model.LiteralType{`string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}
      model.Term{either = (left model.Term{literal = model.Literal{string = "hello"}})⟨model.Term⟩⟨model.Term⟩})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{either = (left model.Term{literal = model.Literal{string = "hello"}})⟨model.Term⟩⟨model.Term⟩}
```

#### either right

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  either = model.EitherType{
                    left = model.Type{literal = model.LiteralType{`string`}},
                    right = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                either = model.EitherType{
                  left = model.Type{literal = model.LiteralType{`string`}},
                  right = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            either = model.EitherType{
              left = model.Type{literal = model.LiteralType{`string`}},
              right = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            either = model.EitherType{
              left = model.Type{literal = model.LiteralType{`string`}},
              right = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}})
        model.Term{
          either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          either = model.EitherType{
            left = model.Type{literal = model.LiteralType{`string`}},
            right = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}
        model.Term{
          either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        either = model.EitherType{
          left = model.Type{literal = model.LiteralType{`string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}
      model.Term{
        either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    either = (right model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}
```

#### either both keys present is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{
              either = model.EitherType{
                left = model.Type{literal = model.LiteralType{`string`}},
                right = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}})
          json.model.Value{
            object = [
              ("left", json.model.Value{string = "hello"})⟨string⟩⟨json.model.Value⟩,
              ("right", json.model.Value{number = 42})⟨string⟩⟨json.model.Value⟩]}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            either = model.EitherType{
              left = model.Type{literal = model.LiteralType{`string`}},
              right = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json.model.Value{
            object = [
              ("left", json.model.Value{string = "hello"})⟨string⟩⟨json.model.Value⟩,
              ("right", json.model.Value{number = 42})⟨string⟩⟨json.model.Value⟩]})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        either = model.EitherType{
          left = model.Type{literal = model.LiteralType{`string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}
      json.model.Value{
        object = [
          ("left", json.model.Value{string = "hello"})⟨string⟩⟨json.model.Value⟩,
          ("right", json.model.Value{number = 42})⟨string⟩⟨json.model.Value⟩]})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

### union types

#### union non-unit variant (string)

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  union = [
                    model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                    model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                union = [
                  model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                  model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{
                literal = model.Literal{
                  string = "hello"}}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          union = [
            model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
            model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{
                literal = model.Literal{
                  string = "hello"}}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        union = [
          model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
          model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"test"},
          field = model.Field{
            name = model.Name{"string"},
            term = model.Term{
              literal = model.Literal{
                string = "hello"}}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"test"},
      field = model.Field{
        name = model.Name{"string"},
        term = model.Term{
          literal = model.Literal{
            string = "hello"}}}}}
```

#### union non-unit variant (bool)

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  union = [
                    model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                    model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                union = [
                  model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                  model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"bool"},
              term = model.Term{literal = model.Literal{boolean = true}}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          union = [
            model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
            model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"bool"},
              term = model.Term{literal = model.Literal{boolean = true}}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        union = [
          model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
          model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"test"},
          field = model.Field{
            name = model.Name{"bool"},
            term = model.Term{literal = model.Literal{boolean = true}}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"test"},
      field = model.Field{
        name = model.Name{"bool"},
        term = model.Term{literal = model.Literal{boolean = true}}}}}
```

#### union unit variant round-trip

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  union = [
                    model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                    model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                union = [
                  model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                  model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          union = [
            model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
            model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        union = [
          model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
          model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"test"},
          field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"test"},
      field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}}
```

#### union unit variant wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          union = [
            model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
            model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        union = [
          model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
          model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"test"},
          field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "\"unit\""
```

#### union non-unit variant wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{
                literal = model.Literal{
                  string = "hello"}}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          union = [
            model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
            model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{
                literal = model.Literal{
                  string = "hello"}}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        union = [
          model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
          model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"test"},
          field = model.Field{
            name = model.Name{"string"},
            term = model.Term{
              literal = model.Literal{
                string = "hello"}}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"string\": \"hello\"}"
```

#### union unit variant legacy object form

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{
              union = [
                model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
          json.model.Value{
            object = [("unit", json.model.Value{object = []⟨(string, json.model.Value)⟩})⟨string⟩⟨json.model.Value⟩]}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
          json.model.Value{
            object = [("unit", json.model.Value{object = []⟨(string, json.model.Value)⟩})⟨string⟩⟨json.model.Value⟩]})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        union = [
          model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
          model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
      json.model.Value{
        object = [("unit", json.model.Value{object = []⟨(string, json.model.Value)⟩})⟨string⟩⟨json.model.Value⟩]})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"test"},
      field = model.Field{name = model.Name{"unit"}, term = model.Term{`unit`}}}}
```

### map types

#### map with plain string keys

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{literal = model.LiteralType{`string`}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{literal = model.LiteralType{`string`}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "b"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "b"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{literal = model.Literal{string = "a"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
              (
                model.Term{literal = model.Literal{string = "b"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
          (
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with plain string keys wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "b"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "b"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{literal = model.Literal{string = "a"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
              (
                model.Term{literal = model.Literal{string = "b"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"a\": 1, \"b\": 2}"
```

#### empty string-keyed map wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{map = maps.fromList⟨model.Term⟩⟨model.Term⟩ []⟨(model.Term, model.Term)⟩})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{map = maps.fromList⟨model.Term⟩⟨model.Term⟩ []⟨(model.Term, model.Term)⟩}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{map = maps.fromList⟨model.Term⟩⟨model.Term⟩ []⟨(model.Term, model.Term)⟩})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{}"
```

#### map with plain string keys, compactMaps=False stays entry-array

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          false
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "b"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        false
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "b"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      false
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{literal = model.Literal{string = "a"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
              (
                model.Term{literal = model.Literal{string = "b"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "[{\"key\": \"a\", \"value\": 1}, {\"key\": \"b\", \"value\": 2}]"
```

#### map with alias-to-string keys

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                (maps.fromList⟨model.Name⟩⟨model.Type⟩
                  [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{variable = model.Name{"EmailAddress"}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              (maps.fromList⟨model.Name⟩⟨model.Type⟩
                [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{variable = model.Name{"EmailAddress"}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{variable = model.Name{"EmailAddress"}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{variable = model.Name{"EmailAddress"}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "alice@example.com"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        (maps.fromList⟨model.Name⟩⟨model.Type⟩
          [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{variable = model.Name{"EmailAddress"}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "alice@example.com"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{variable = model.Name{"EmailAddress"}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{literal = model.Literal{string = "alice@example.com"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{literal = model.Literal{string = "alice@example.com"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with alias-to-string keys wire shape (direct string type, same shape)

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "alice@example.com"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{string = "alice@example.com"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{literal = model.Literal{string = "alice@example.com"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"alice@example.com\": 1}"
```

#### map with wrap(string) keys

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      wrap = model.Type{
                        literal = model.LiteralType{
                          `string`}}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{
                    wrap = model.Type{
                      literal = model.LiteralType{
                        `string`}}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                wrap = model.Type{
                  literal = model.LiteralType{
                    `string`}}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{literal = model.Literal{string = "k1"}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{literal = model.Literal{string = "k1"}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"test"},
                    body = model.Term{literal = model.Literal{string = "k1"}}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"test"},
                body = model.Term{literal = model.Literal{string = "k1"}}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with wrap(string) keys wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{literal = model.Literal{string = "k1"}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{literal = model.Literal{string = "k1"}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"test"},
                    body = model.Term{literal = model.Literal{string = "k1"}}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"k1\": 1}"
```

#### map with wrap(wrap(string)) keys (transitive)

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      wrap = model.Type{
                        wrap = model.Type{
                          literal = model.LiteralType{
                            `string`}}}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{
                    wrap = model.Type{
                      wrap = model.Type{
                        literal = model.LiteralType{
                          `string`}}}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                wrap = model.Type{
                  wrap = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                wrap = model.Type{
                  wrap = model.Type{
                    literal = model.LiteralType{
                      `string`}}}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"test"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "k1"}}}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{
              wrap = model.Type{
                wrap = model.Type{
                  literal = model.LiteralType{
                    `string`}}}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"test"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "k1"}}}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{
            wrap = model.Type{
              wrap = model.Type{
                literal = model.LiteralType{
                  `string`}}}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"test"},
                    body = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"test"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "k1"}}}}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"test"},
                body = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"test"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "k1"}}}}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with wrap(alias-to-string) keys

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                (maps.fromList⟨model.Name⟩⟨model.Type⟩
                  [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      wrap = model.Type{
                        variable = model.Name{"EmailAddress"}}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              (maps.fromList⟨model.Name⟩⟨model.Type⟩
                [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{
                    wrap = model.Type{
                      variable = model.Name{"EmailAddress"}}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                wrap = model.Type{
                  variable = model.Name{"EmailAddress"}}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          (maps.fromList⟨model.Name⟩⟨model.Type⟩
            [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{wrap = model.Type{variable = model.Name{"EmailAddress"}}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{literal = model.Literal{string = "alice@example.com"}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        (maps.fromList⟨model.Name⟩⟨model.Type⟩
          [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{wrap = model.Type{variable = model.Name{"EmailAddress"}}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test"},
                      body = model.Term{literal = model.Literal{string = "alice@example.com"}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [(model.Name{"EmailAddress"}, model.Type{literal = model.LiteralType{`string`}})⟨model.Name⟩⟨model.Type⟩])
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{wrap = model.Type{variable = model.Name{"EmailAddress"}}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"test"},
                    body = model.Term{literal = model.Literal{string = "alice@example.com"}}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"test"},
                body = model.Term{literal = model.Literal{string = "alice@example.com"}}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with plain string keys legacy array form

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{
              map = model.MapType{
                keys = model.Type{literal = model.LiteralType{`string`}},
                values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
          json.model.Value{
            array = [
              json.model.Value{
                object = [
                  ("key", json.model.Value{string = "a"})⟨string⟩⟨json.model.Value⟩,
                  ("value", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]},
              json.model.Value{
                object = [
                  ("key", json.model.Value{string = "b"})⟨string⟩⟨json.model.Value⟩,
                  ("value", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]}]}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
          json.model.Value{
            array = [
              json.model.Value{
                object = [
                  ("key", json.model.Value{string = "a"})⟨string⟩⟨json.model.Value⟩,
                  ("value", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]},
              json.model.Value{
                object = [
                  ("key", json.model.Value{string = "b"})⟨string⟩⟨json.model.Value⟩,
                  ("value", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]}]})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      json.model.Value{
        array = [
          json.model.Value{
            object = [
              ("key", json.model.Value{string = "a"})⟨string⟩⟨json.model.Value⟩,
              ("value", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]},
          json.model.Value{
            object = [
              ("key", json.model.Value{string = "b"})⟨string⟩⟨json.model.Value⟩,
              ("value", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]}]})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
          (
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with record keys stays entry-array (even single-field record)

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{
                    record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    record = model.Record{
                      typeName = model.Name{"test"},
                      fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "k1"}}}]}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{
              record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    record = model.Record{
                      typeName = model.Name{"test"},
                      fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "k1"}}}]}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{
            record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{
                  record = model.Record{
                    typeName = model.Name{"test"},
                    fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "k1"}}}]}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{
              record = model.Record{
                typeName = model.Name{"test"},
                fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "k1"}}}]}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with record keys wire shape (unchanged array form)

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    record = model.Record{
                      typeName = model.Name{"RecordKey"},
                      fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "k1"}}}]}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{
              record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    record = model.Record{
                      typeName = model.Name{"RecordKey"},
                      fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "k1"}}}]}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{
            record = [model.FieldType{name = model.Name{"value"}, type = model.Type{literal = model.LiteralType{`string`}}}]},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{
                  record = model.Record{
                    typeName = model.Name{"RecordKey"},
                    fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "k1"}}}]}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "[{\"key\": {\"value\": \"k1\"}, \"value\": 1}]"
```

#### map with union keys stays entry-array

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      union = [
                        model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                        model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{
                    union = [
                      model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                      model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                      model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                union = [
                  model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                  model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                union = [
                  model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                  model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"test"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{literal = model.Literal{string = "k1"}}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{
              union = [
                model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"test"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{literal = model.Literal{string = "k1"}}}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"test"},
                    field = model.Field{
                      name = model.Name{"string"},
                      term = model.Term{literal = model.Literal{string = "k1"}}}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{
              inject = model.Injection{
                typeName = model.Name{"test"},
                field = model.Field{
                  name = model.Name{"string"},
                  term = model.Term{literal = model.Literal{string = "k1"}}}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with list keys stays entry-array

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      list = model.Type{
                        literal = model.LiteralType{
                          `string`}}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{
                    list = model.Type{
                      literal = model.LiteralType{
                        `string`}}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                list = model.Type{
                  literal = model.LiteralType{
                    `string`}}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{list = model.Type{literal = model.LiteralType{`string`}}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{list = [model.Term{literal = model.Literal{string = "k1"}}]},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{list = model.Type{literal = model.LiteralType{`string`}}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{list = [model.Term{literal = model.Literal{string = "k1"}}]},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{list = model.Type{literal = model.LiteralType{`string`}}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{list = [model.Term{literal = model.Literal{string = "k1"}}]},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{list = [model.Term{literal = model.Literal{string = "k1"}}]},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### map with optional keys stays entry-array

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{
                      optional = model.Type{
                        literal = model.LiteralType{
                          `string`}}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        `string`}}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{
                optional = model.Type{
                  literal = model.LiteralType{
                    `string`}}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{optional = given model.Term{literal = model.Literal{string = "k1"}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{optional = given model.Term{literal = model.Literal{string = "k1"}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{optional = given model.Term{literal = model.Literal{string = "k1"}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{optional = given model.Term{literal = model.Literal{string = "k1"}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

### variables

#### variable at a string-typed position

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`string`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`string`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{variable = model.Name{"lon42"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{variable = model.Name{"lon42"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{variable = model.Name{"lon42"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{variable = model.Name{"lon42"}}
```

#### variable at a string-typed position wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{variable = model.Name{"lon42"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{variable = model.Name{"lon42"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{variable = model.Name{"lon42"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"@var\": \"lon42\"}"
```

#### string value adjacent in shape to the variable marker is unaffected

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`string`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`string`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{literal = model.Literal{string = "@var"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{literal = model.Literal{string = "@var"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{literal = model.Literal{string = "@var"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{literal = model.Literal{string = "@var"}}
```

#### string value adjacent in shape to the variable marker wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{literal = model.Literal{string = "@var"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{literal = model.Literal{string = "@var"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{literal = model.Literal{string = "@var"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "\"@var\""
```

#### variable with a qualified name

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{literal = model.LiteralType{`string`}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{literal = model.LiteralType{`string`}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{variable = model.Name{"example.ns.lon42"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{variable = model.Name{"example.ns.lon42"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{variable = model.Name{"example.ns.lon42"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{variable = model.Name{"example.ns.lon42"}}
```

#### variable with a qualified name wire shape

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}})
        model.Term{variable = model.Name{"example.ns.lon42"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{`string`}}
        model.Term{variable = model.Name{"example.ns.lon42"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      model.Term{variable = model.Name{"example.ns.lon42"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"@var\": \"example.ns.lon42\"}"
```

#### variable in a record field

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"latitude"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                    model.FieldType{
                      name = model.Name{"longitude"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                record = [
                  model.FieldType{
                    name = model.Name{"latitude"},
                    type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                  model.FieldType{
                    name = model.Name{"longitude"},
                    type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"latitude"},
                type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
              model.FieldType{
                name = model.Name{"longitude"},
                type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"latitude"},
                type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
              model.FieldType{
                name = model.Name{"longitude"},
                type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}}]})
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{
                name = model.Name{"latitude"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 47.6:float64}}}},
              model.Field{name = model.Name{"longitude"}, term = model.Term{variable = model.Name{"lon42"}}}]}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          record = [
            model.FieldType{
              name = model.Name{"latitude"},
              type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
            model.FieldType{
              name = model.Name{"longitude"},
              type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}}]}
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{
                name = model.Name{"latitude"},
                term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 47.6:float64}}}},
              model.Field{name = model.Name{"longitude"}, term = model.Term{variable = model.Name{"lon42"}}}]}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        record = [
          model.FieldType{
            name = model.Name{"latitude"},
            type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
          model.FieldType{
            name = model.Name{"longitude"},
            type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}}]}
      model.Term{
        record = model.Record{
          typeName = model.Name{"test"},
          fields = [
            model.Field{
              name = model.Name{"latitude"},
              term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 47.6:float64}}}},
            model.Field{name = model.Name{"longitude"}, term = model.Term{variable = model.Name{"lon42"}}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"test"},
      fields = [
        model.Field{
          name = model.Name{"latitude"},
          term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 47.6:float64}}}},
        model.Field{name = model.Name{"longitude"}, term = model.Term{variable = model.Name{"lon42"}}}]}}
```

#### variable as a list element

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{list = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{list = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{variable = model.Name{"b"}},
            model.Term{literal = model.Literal{string = "c"}}]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{
          list = [
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{variable = model.Name{"b"}},
            model.Term{literal = model.Literal{string = "c"}}]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{
        list = [
          model.Term{literal = model.Literal{string = "a"}},
          model.Term{variable = model.Name{"b"}},
          model.Term{literal = model.Literal{string = "c"}}]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{variable = model.Name{"b"}},
      model.Term{literal = model.Literal{string = "c"}}]}
```

#### variable as a set element

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{set = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{set = set{model.Term{variable = model.Name{"x"}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{set = set{model.Term{variable = model.Name{"x"}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{set = set{model.Term{variable = model.Name{"x"}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{set = set{model.Term{variable = model.Name{"x"}}}}
```

#### variable as an optional payload

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{optional = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{optional = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{optional = given model.Term{variable = model.Name{"opt1"}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{optional = given model.Term{variable = model.Name{"opt1"}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{optional = given model.Term{variable = model.Name{"opt1"}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term model.Term{optional = given model.Term{variable = model.Name{"opt1"}}}
```

#### variable as a union payload

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  union = [
                    model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                    model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                    model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                union = [
                  model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
                  model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
                  model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            union = [
              model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
              model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]})
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{variable = model.Name{"u1"}}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          union = [
            model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
            model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
        model.Term{
          inject = model.Injection{
            typeName = model.Name{"test"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{variable = model.Name{"u1"}}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        union = [
          model.FieldType{name = model.Name{"bool"}, type = model.Type{literal = model.LiteralType{`boolean`}}},
          model.FieldType{name = model.Name{"string"}, type = model.Type{literal = model.LiteralType{`string`}}},
          model.FieldType{name = model.Name{"unit"}, type = model.Type{`unit`}}]}
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"test"},
          field = model.Field{
            name = model.Name{"string"},
            term = model.Term{variable = model.Name{"u1"}}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"test"},
      field = model.Field{
        name = model.Name{"string"},
        term = model.Term{variable = model.Name{"u1"}}}}}
```

#### variable as a wrapped-type body

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{wrap = model.WrappedTerm{typeName = model.Name{"test"}, body = model.Term{variable = model.Name{"w1"}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{wrap = model.WrappedTerm{typeName = model.Name{"test"}, body = model.Term{variable = model.Name{"w1"}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{wrap = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{wrap = model.WrappedTerm{typeName = model.Name{"test"}, body = model.Term{variable = model.Name{"w1"}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{wrap = model.WrappedTerm{typeName = model.Name{"test"}, body = model.Term{variable = model.Name{"w1"}}}}
```

#### variable as a map value

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{literal = model.LiteralType{`string`}},
                    values = model.Type{literal = model.LiteralType{`string`}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{literal = model.LiteralType{`string`}},
                  values = model.Type{literal = model.LiteralType{`string`}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{`string`}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{`string`}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [(model.Term{literal = model.Literal{string = "a"}}, model.Term{variable = model.Name{"v1"}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{`string`}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [(model.Term{literal = model.Literal{string = "a"}}, model.Term{variable = model.Name{"v1"}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{`string`}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [(model.Term{literal = model.Literal{string = "a"}}, model.Term{variable = model.Name{"v1"}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [(model.Term{literal = model.Literal{string = "a"}}, model.Term{variable = model.Name{"v1"}})⟨model.Term⟩⟨model.Term⟩]}
```

#### variable as a map key forces entry-array form for the whole map

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"k1"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "k2"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"k1"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "k2"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{variable = model.Name{"k1"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
              (
                model.Term{literal = model.Literal{string = "k2"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "[{\"key\": \"k2\", \"value\": 2}, {\"key\": {\"@var\": \"k1\"}, \"value\": 1}]"
```

#### variable as a map key round-trips

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
      (λe:string. e)
      (λdecoded:model.Term. print.model.term decoded)
      (logic.ifElse⟨either string model.Term⟩
        (equality.equal⟨either string string⟩
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
              (decode.jsonCoder
                maps.empty⟨model.Name⟩⟨model.Type⟩
                true
                model.Name{"test"}
                model.Type{
                  map = model.MapType{
                    keys = model.Type{literal = model.LiteralType{`string`}},
                    values = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}})
              json))
          (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
            (λt:model.Term. print.model.term t)
            (decode.fromJson
              maps.empty⟨model.Name⟩⟨model.Type⟩
              true
              model.Name{"test"}
              model.Type{
                map = model.MapType{
                  keys = model.Type{literal = model.LiteralType{`string`}},
                  values = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}
              json)))
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}}
          json)
        (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩))
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{`string`}},
              values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"k1"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "k2"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{`string`}},
            values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"k1"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{string = "k2"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{variable = model.Name{"k1"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
              (
                model.Term{literal = model.Literal{string = "k2"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{variable = model.Name{"k1"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩,
          (
            model.Term{literal = model.Literal{string = "k2"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### variable encoded via the untyped fallback path

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{variable = model.Name{"Unresolved"}})
        model.Term{variable = model.Name{"lon42"}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{variable = model.Name{"Unresolved"}}
        model.Term{variable = model.Name{"lon42"}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{variable = model.Name{"Unresolved"}}
      model.Term{variable = model.Name{"lon42"}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"@var\": \"lon42\"}"
```

#### malformed variable marker with a non-string payload is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{`string`}})
          json.model.Value{object = [("@var", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{`string`}}
          json.model.Value{object = [("@var", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{`string`}}
      json.model.Value{object = [("@var", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

### integer decoding range

#### int8 128 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
          json.model.Value{number = 128}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
          json.model.Value{number = 128})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
      json.model.Value{number = 128})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int8 -129 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
          json.model.Value{number = -129}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
          json.model.Value{number = -129})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
      json.model.Value{number = -129})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int16 32768 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}})
          json.model.Value{number = 32768}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
          json.model.Value{number = 32768})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
      json.model.Value{number = 32768})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int32 2147483648 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
          json.model.Value{number = 2147483648}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json.model.Value{number = 2147483648})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      json.model.Value{number = 2147483648})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int32 -2147483649 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
          json.model.Value{number = -2147483649}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json.model.Value{number = -2147483649})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      json.model.Value{number = -2147483649})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### uint8 256 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}})
          json.model.Value{number = 256}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
          json.model.Value{number = 256})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
      json.model.Value{number = 256})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### uint8 -1 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}})
          json.model.Value{number = -1}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
          json.model.Value{number = -1})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
      json.model.Value{number = -1})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### uint16 65536 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}})
          json.model.Value{number = 65536}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
          json.model.Value{number = 65536})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
      json.model.Value{number = 65536})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### uint32 -1 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}})
          json.model.Value{number = -1}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
          json.model.Value{number = -1})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
      json.model.Value{number = -1})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### uint32 4294967296 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}})
          json.model.Value{number = 4294967296}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
          json.model.Value{number = 4294967296})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
      json.model.Value{number = 4294967296})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int32 1.5 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
          json.model.Value{number = 1.5}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json.model.Value{number = 1.5})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      json.model.Value{number = 1.5})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int32 2.9 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
          json.model.Value{number = 2.9}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json.model.Value{number = 2.9})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      json.model.Value{number = 2.9})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int32 -1.5 is rejected

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "rejected")
  (λdecoded:model.Term. strings.concat2 "unexpected: " (print.model.term decoded))
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
          json.model.Value{number = -1.5}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json.model.Value{number = -1.5})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      json.model.Value{number = -1.5})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: "rejected"
```

#### int8 127 is accepted

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
          json.model.Value{number = 127}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
          json.model.Value{number = 127})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
      json.model.Value{number = 127})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 127:int8}}}
```

#### int8 -128 is accepted

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
          json.model.Value{number = -128}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
          json.model.Value{number = -128})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
      json.model.Value{number = -128})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = -128:int8}}}
```

#### uint8 255 is accepted

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}})
          json.model.Value{number = 255}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
          json.model.Value{number = 255})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
      json.model.Value{number = 255})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 255:uint8}}}
```

#### int32 2147483647 is accepted

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
          json.model.Value{number = 2147483647}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json.model.Value{number = 2147483647})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      json.model.Value{number = 2147483647})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2147483647:int32}}}
```

#### int32 -2147483648 is accepted

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
          json.model.Value{number = -2147483648}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
          json.model.Value{number = -2147483648})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      json.model.Value{number = -2147483648})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = -2147483648:int32}}}
```

#### uint32 4294967295 is accepted

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λdecoded:model.Term. print.model.term decoded)
  (logic.ifElse⟨either string model.Term⟩
    (equality.equal⟨either string string⟩
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (coders.Coder/decode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
          (decode.jsonCoder
            maps.empty⟨model.Name⟩⟨model.Type⟩
            true
            model.Name{"test"}
            model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}})
          json.model.Value{number = 4294967295}))
      (eithers.map⟨model.Term⟩⟨string⟩⟨string⟩
        (λt:model.Term. print.model.term t)
        (decode.fromJson
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
          json.model.Value{number = 4294967295})))
    (decode.fromJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
      json.model.Value{number = 4294967295})
    (left "staged jsonCoder decode disagrees with fromJson")⟨string⟩⟨model.Term⟩)
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4294967295:uint32}}}
```

### wire shape

#### int8

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int8`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int8 = 42:int8}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "42"
```

#### int16

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int16`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int16 = 1000:int16}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "1000"
```

#### int32

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100003:int32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100003:int32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100003:int32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "100003"
```

#### uint8

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 200:uint8}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 200:uint8}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint8`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{uint8 = 200:uint8}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "200"
```

#### uint16

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 50003:uint16}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 50003:uint16}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint16`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{uint16 = 50003:uint16}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "50003"
```

#### uint32

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4000000001:uint32}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4000000001:uint32}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint32`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{uint32 = 4000000001:uint32}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "4000000001"
```

#### int64

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000007:int64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000007:int64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`int64`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{int64 = 1000000000007:int64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "\"1000000000007\""
```

#### uint64

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint64`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 1000000000007:uint64}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint64`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 1000000000007:uint64}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`uint64`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{uint64 = 1000000000007:uint64}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "\"1000000000007\""
```

#### bigint

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{literal = model.LiteralType{integer = model.IntegerType{`bigint`}}})
        model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1000000000007:bigint}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{literal = model.LiteralType{integer = model.IntegerType{`bigint`}}}
        model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1000000000007:bigint}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{literal = model.LiteralType{integer = model.IntegerType{`bigint`}}}
      model.Term{literal = model.Literal{integer = model.IntegerValue{bigint = 1000000000007:bigint}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "\"1000000000007\""
```

#### record fields are emitted in declaration order

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"zeta"},
                type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
              model.FieldType{name = model.Name{"alpha"}, type = model.Type{literal = model.LiteralType{`string`}}}]})
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{
                name = model.Name{"zeta"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
              model.Field{name = model.Name{"alpha"}, term = model.Term{literal = model.Literal{string = "a"}}}]}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          record = [
            model.FieldType{
              name = model.Name{"zeta"},
              type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
            model.FieldType{name = model.Name{"alpha"}, type = model.Type{literal = model.LiteralType{`string`}}}]}
        model.Term{
          record = model.Record{
            typeName = model.Name{"test"},
            fields = [
              model.Field{
                name = model.Name{"zeta"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
              model.Field{name = model.Name{"alpha"}, term = model.Term{literal = model.Literal{string = "a"}}}]}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        record = [
          model.FieldType{
            name = model.Name{"zeta"},
            type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}},
          model.FieldType{name = model.Name{"alpha"}, type = model.Type{literal = model.LiteralType{`string`}}}]}
      model.Term{
        record = model.Record{
          typeName = model.Name{"test"},
          fields = [
            model.Field{
              name = model.Name{"zeta"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
            model.Field{name = model.Name{"alpha"}, term = model.Term{literal = model.Literal{string = "a"}}}]}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "{\"zeta\": 1, \"alpha\": \"a\"}"
```

#### set elements are emitted in canonical order

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}})
        model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
        model.Term{
          set = set{
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
      model.Term{
        set = set{
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "[1, 2, 3]"
```

#### set of strings is emitted in canonical order

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{set = model.Type{literal = model.LiteralType{`string`}}})
        model.Term{
          set = set{
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}}}})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
        model.Term{
          set = set{
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{string = "b"}}}}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{set = model.Type{literal = model.LiteralType{`string`}}}
      model.Term{
        set = set{
          model.Term{literal = model.Literal{string = "a"}},
          model.Term{literal = model.Literal{string = "b"}}}})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "[\"a\", \"b\"]"
```

#### map entries are emitted in canonical key order

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λjson:json.model.Value. writer.printJson json)
  (logic.ifElse⟨either string json.model.Value⟩
    (equality.equal⟨either string json.model.Value⟩
      (coders.Coder/encode⟨model.Term⟩⟨json.model.Value⟩⟨string⟩
        (decode.jsonCoder
          maps.empty⟨model.Name⟩⟨model.Type⟩
          true
          model.Name{"test"}
          model.Type{
            map = model.MapType{
              keys = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
              values = model.Type{literal = model.LiteralType{`string`}}}})
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                  model.Term{literal = model.Literal{string = "c"}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩]})
      (encode.toJson
        maps.empty⟨model.Name⟩⟨model.Type⟩
        true
        model.Name{"test"}
        model.Type{
          map = model.MapType{
            keys = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            values = model.Type{literal = model.LiteralType{`string`}}}}
        model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                  model.Term{literal = model.Literal{string = "c"}})⟨model.Term⟩⟨model.Term⟩,
                (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩]}))
    (encode.toJson
      maps.empty⟨model.Name⟩⟨model.Type⟩
      true
      model.Name{"test"}
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
          values = model.Type{literal = model.LiteralType{`string`}}}}
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                model.Term{literal = model.Literal{string = "c"}})⟨model.Term⟩⟨model.Term⟩,
              (
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{string = "a"}})⟨model.Term⟩⟨model.Term⟩]})
    (left "staged jsonCoder encode disagrees with toJson")⟨string⟩⟨json.model.Value⟩)
expected: "[{\"key\": 1, \"value\": \"a\"}, {\"key\": 3, \"value\": \"c\"}]"
```
