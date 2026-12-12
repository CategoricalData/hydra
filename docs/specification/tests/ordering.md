<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.ordering

Generated from the kernel test module `hydra.core.test.ordering` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/ordering.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.equality as equality
import hydra.core.lib.literals as literals
import hydra.core.lib.ordering as ordering
import hydra.core.model as model
import hydra.core.print.util as print.util
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
import hydra.core.util as util
```

## ordering

### Name comparison

#### name less than (alphabetic)

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "apple"}}}}
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "banana"}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### name equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "hello"}}}}
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### name greater than

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "zebra"}}}}
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "apple"}}}})
expected: print.util.comparison util.Comparison{greaterThan}
```

#### qualified name less than

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "hydra.core.model.Term"}}}}
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "hydra.core.model.Type"}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### qualified name equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "hydra.core.model.Term"}}}}
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "hydra.core.model.Term"}}}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### name equality true

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "foo"}}}}
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "foo"}}}})
expected: (λb:boolean. literals.printBoolean b) true
```

#### name equality false

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "foo"}}}}
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"hydra.core.model.Name"},
        body = model.Term{literal = model.Literal{string = "bar"}}}})
expected: (λb:boolean. literals.printBoolean b) false
```

### Literal comparison

#### int32 literal less than

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### int32 literal equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### string literal less than

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{literal = model.Literal{string = "aaa"}}
    model.Term{literal = model.Literal{string = "bbb"}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### boolean false < true

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{literal = model.Literal{boolean = false}}
    model.Term{literal = model.Literal{boolean = true}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### boolean true == true

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{literal = model.Literal{boolean = true}}
    model.Term{literal = model.Literal{boolean = true}})
expected: print.util.comparison util.Comparison{equalTo}
```

### Decimal comparison

#### 1.1 < 1.2 (different value)

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{literal = model.Literal{decimal = 1.1}}
    model.Term{literal = model.Literal{decimal = 1.2}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### 1.1 compareTo 1.1 (same value, same scale)

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{literal = model.Literal{decimal = 1.1}}
    model.Term{literal = model.Literal{decimal = 1.1}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### 1.1 equals 1.1 (same value, same scale)

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{literal = model.Literal{decimal = 1.1}}
    model.Term{literal = model.Literal{decimal = 1.1}})
expected: (λb:boolean. literals.printBoolean b) true
```

### Record comparison (monomorphic)

#### person less than by firstName

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### person less than by lastName

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Jones"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### person less than by age

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### person equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### latLon less than by lat

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypeLatLonName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 10.0:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 20.0:float32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypeLatLonName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 15.0:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 20.0:float32}}}}]}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### latLon less than by lon

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypeLatLonName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 10.0:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 20.0:float32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypeLatLonName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 10.0:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 25.0:float32}}}}]}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### latLon equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypeLatLonName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 10.0:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 20.0:float32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypeLatLonName,
        fields = [
          model.Field{
            name = model.Name{"lat"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 10.0:float32}}}},
          model.Field{
            name = model.Name{"lon"},
            term = model.Term{literal = model.Literal{float = model.FloatValue{float32 = 20.0:float32}}}}]}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### person equality true

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: (λb:boolean. literals.printBoolean b) true
```

#### person equality false

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
    model.Term{
      record = model.Record{
        typeName = testTypes.testTypePersonName,
        fields = [
          model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
          model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
          model.Field{
            name = model.Name{"age"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}})
expected: (λb:boolean. literals.printBoolean b) false
```

### Polymorphic type comparison

#### LatLonPoly Int32 less than by lat

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 15:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### LatLonPoly Int32 less than by lon

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### LatLonPoly Int32 equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### LatLonPoly String less than

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{name = model.Name{"lat"}, term = model.Term{literal = model.Literal{string = "10N"}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{literal = model.Literal{string = "20W"}}}]}},
        type = model.Type{literal = model.LiteralType{`string`}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{name = model.Name{"lat"}, term = model.Term{literal = model.Literal{string = "15N"}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{literal = model.Literal{string = "20W"}}}]}},
        type = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### LatLonPoly String equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{name = model.Name{"lat"}, term = model.Term{literal = model.Literal{string = "10N"}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{literal = model.Literal{string = "20W"}}}]}},
        type = model.Type{literal = model.LiteralType{`string`}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{name = model.Name{"lat"}, term = model.Term{literal = model.Literal{string = "10N"}}},
              model.Field{name = model.Name{"lon"}, term = model.Term{literal = model.Literal{string = "20W"}}}]}},
        type = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### PersonOrSomething person vs person

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypePersonOrSomethingName,
            field = model.Field{
              name = model.Name{"person"},
              term = model.Term{
                record = model.Record{
                  typeName = testTypes.testTypePersonName,
                  fields = [
                    model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                    model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                    model.Field{
                      name = model.Name{"age"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}}},
        type = model.Type{
          list = model.Type{
            variable = testTypes.testTypePersonName}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypePersonOrSomethingName,
            field = model.Field{
              name = model.Name{"person"},
              term = model.Term{
                record = model.Record{
                  typeName = testTypes.testTypePersonName,
                  fields = [
                    model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Bob"}}},
                    model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                    model.Field{
                      name = model.Name{"age"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}}},
        type = model.Type{
          list = model.Type{
            variable = testTypes.testTypePersonName}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### PersonOrSomething person equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypePersonOrSomethingName,
            field = model.Field{
              name = model.Name{"person"},
              term = model.Term{
                record = model.Record{
                  typeName = testTypes.testTypePersonName,
                  fields = [
                    model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                    model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                    model.Field{
                      name = model.Name{"age"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}}},
        type = model.Type{
          list = model.Type{
            variable = testTypes.testTypePersonName}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          inject = model.Injection{
            typeName = testTypes.testTypePersonOrSomethingName,
            field = model.Field{
              name = model.Name{"person"},
              term = model.Term{
                record = model.Record{
                  typeName = testTypes.testTypePersonName,
                  fields = [
                    model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
                    model.Field{name = model.Name{"lastName"}, term = model.Term{literal = model.Literal{string = "Smith"}}},
                    model.Field{
                      name = model.Name{"age"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}}}},
        type = model.Type{
          list = model.Type{
            variable = testTypes.testTypePersonName}}}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### LatLonPoly Int32 equality true

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: (λb:boolean. literals.printBoolean b) true
```

#### LatLonPoly Int32 equality false

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          record = model.Record{
            typeName = testTypes.testTypeLatLonPolyName,
            fields = [
              model.Field{
                name = model.Name{"lat"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
              model.Field{
                name = model.Name{"lon"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}}]}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: (λb:boolean. literals.printBoolean b) false
```

### Union comparison

#### Number int variant less than

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 10:int32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 20:int32}}}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### Number int variant equal

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: print.util.comparison util.Comparison{equalTo}
```

#### Number float variant less than

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"float"},
          term = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float32 = 1.5:float32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"float"},
          term = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float32 = 2.5:float32}}}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### Number float vs int -- by variant NAME not declared order (float < int)

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"float"},
          term = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float32 = 100.0:float32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 1:int32}}}}}})
expected: print.util.comparison util.Comparison{lessThan}
```

#### Number int vs float -- by variant NAME not declared order (int > float)

```
actual: print.util.comparison
  (ordering.compare⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 1:int32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"float"},
          term = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float32 = 100.0:float32}}}}}})
expected: print.util.comparison util.Comparison{greaterThan}
```

#### Number int equality true

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}})
expected: (λb:boolean. literals.printBoolean b) true
```

#### Number int equality false (different value)

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 43:int32}}}}}})
expected: (λb:boolean. literals.printBoolean b) false
```

#### Number equality false (different variant)

```
actual: (λb:boolean. literals.printBoolean b)
  (equality.equal⟨model.Term⟩
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"int"},
          term = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}
    model.Term{
      inject = model.Injection{
        typeName = testTypes.testTypeNumberName,
        field = model.Field{
          name = model.Name{"float"},
          term = model.Term{
            literal = model.Literal{
              float = model.FloatValue{
                float32 = 42.0:float32}}}}}})
expected: (λb:boolean. literals.printBoolean b) false
```
