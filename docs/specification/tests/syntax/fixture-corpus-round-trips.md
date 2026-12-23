<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / fixture corpus round-trips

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

### fixture corpus round-trips

#### corpus: testDataArthur (nominal record)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term testTerms.testDataArthur))
expected: print.model.term testTerms.testDataArthur
```

#### corpus: testTypePerson (record)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypePerson))
expected: print.model.type testTypes.testTypePerson
```

#### corpus: testTypeUnionMonomorphic (monomorphic union)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeUnionMonomorphic))
expected: print.model.type testTypes.testTypeUnionMonomorphic
```

#### corpus: testTypeLatLonPoly (polymorphic record, single forall)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeLatLonPoly))
expected: print.model.type testTypes.testTypeLatLonPoly
```

#### corpus: testTypeTriple (triple forall)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeTriple))
expected: print.model.type testTypes.testTypeTriple
```

#### corpus: testTypeList (self-recursive polymorphic record)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeList))
expected: print.model.type testTypes.testTypeList
```

#### corpus: testTypeUnionPolymorphicRecursive (self-recursive polymorphic union)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeUnionPolymorphicRecursive))
expected: print.model.type testTypes.testTypeUnionPolymorphicRecursive
```

#### corpus: testTypeUnionPolymorphicRecursiveListWrapped (list-wrapped recursive union)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeUnionPolymorphicRecursiveListWrapped))
expected: print.model.type testTypes.testTypeUnionPolymorphicRecursiveListWrapped
```

#### corpus: testTypeStringAlias (wrap)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeStringAlias))
expected: print.model.type testTypes.testTypeStringAlias
```

#### corpus: testTypePolymorphicWrapper (forall + wrap + list)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypePolymorphicWrapper))
expected: print.model.type testTypes.testTypePolymorphicWrapper
```

#### corpus: testTypeSymmetricTriple (two-variable forall + wrap + applied type)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeSymmetricTriple))
expected: print.model.type testTypes.testTypeSymmetricTriple
```

#### corpus: optionalStringType

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.optionalStringType))
expected: print.model.type testTypes.optionalStringType
```

#### corpus: listOfSetOfStringsType (nested containers)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.listOfSetOfStringsType))
expected: print.model.type testTypes.listOfSetOfStringsType
```

#### corpus: mapOfStringsToIntsType

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.mapOfStringsToIntsType))
expected: print.model.type testTypes.mapOfStringsToIntsType
```

#### corpus: eitherStringOrInt8Type

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.eitherStringOrInt8Type))
expected: print.model.type testTypes.eitherStringOrInt8Type
```

#### corpus: concatType (curried function type)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.concatType))
expected: print.model.type testTypes.concatType
```

#### corpus: testTypeTimestamp (union with a uint64 variant)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeTimestamp))
expected: print.model.type testTypes.testTypeTimestamp
```
