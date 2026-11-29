module Hydra.Sources.Test.TestTypes where

-- Standard imports for kernel test fixtures
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Phantoms                as Phantoms hiding ((++), (>:))
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Data.List                    as L
import qualified Data.Map                     as M

import Hydra.Core.Overlay.Haskell.Dsl.Base (name, (>:))
import qualified Hydra.Core.Dsl.Packaging        as DPackaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types              as Types
import           Prelude hiding ((++))

ns :: ModuleName
ns = ModuleName "hydra.core.test.testTypes"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> (kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata ((Just "Type definitions for the test suite"))}
  where
    definitions = [
      toDefinition compareStringsType,
      toDefinition concatType,
      toDefinition eitherStringOrInt8Type,
      toDefinition eitherStringOrInt8TypeName,
      toDefinition exampleProjectionType,
      toDefinition listOfInt16sType,
      toDefinition listOfInt8sType,
      toDefinition listOfListsOfStringsType,
      toDefinition listOfSetOfStringsType,
      toDefinition listOfStringsType,
      toDefinition mapOfStringsToIntsType,
      toDefinition optionalInt16Type,
      toDefinition optionalInt8Type,
      toDefinition optionalStringType,
      toDefinition setOfStringsType,
      toDefinition stringOrIntName,
      toDefinition stringOrIntType,
      toDefinition testTypeBox,
      toDefinition testTypeBoxName,
      toDefinition testTypeBuddyListA,
      toDefinition testTypeBuddyListAName,
      toDefinition testTypeBuddyListB,
      toDefinition testTypeBuddyListBName,
      toDefinition testTypeComparison,
      toDefinition testTypeComparisonName,
      toDefinition testTypeEither,
      toDefinition testTypeEitherName,
      toDefinition testTypeHydraLiteralType,
      toDefinition testTypeHydraLiteralTypeName,
      toDefinition testTypeHydraType,
      toDefinition testTypeHydraTypeName,
      toDefinition testTypeIntList,
      toDefinition testTypeIntListName,
      toDefinition testTypeLatLon,
      toDefinition testTypeLatLonName,
      toDefinition testTypeLatLonPoly,
      toDefinition testTypeLatLonPolyName,
      toDefinition testTypeList,
      toDefinition testTypeListName,
      toDefinition testTypeName,
      toDefinition testTypeNestedTypeApplication,
      toDefinition testTypeNestedTypeApplicationName,
      toDefinition testTypeNumber,
      toDefinition testTypeNumberName,
      toDefinition testTypePerson,
      toDefinition testTypePersonName,
      toDefinition testTypePersonOrSomething,
      toDefinition testTypePersonOrSomethingName,
      toDefinition testTypePoint,
      toDefinition testTypePointName,
      toDefinition testTypePolymorphicWrapper,
      toDefinition testTypePolymorphicWrapperName,
      toDefinition testTypeSimpleNumber,
      toDefinition testTypeSimpleNumberName,
      toDefinition testTypeStringAlias,
      toDefinition testTypeStringAliasName,
      toDefinition testTypeSymmetricTriple,
      toDefinition testTypeSymmetricTripleName,
      toDefinition testTypeTimestamp,
      toDefinition testTypeTimestampName,
      toDefinition testTypeTriple,
      toDefinition testTypeTripleName,
      toDefinition testTypeUnionMonomorphic,
      toDefinition testTypeUnionMonomorphicName,
      toDefinition testTypeUnionPolymorphicRecursive,
      toDefinition testTypeUnionPolymorphicRecursiveListWrapped,
      toDefinition testTypeUnionPolymorphicRecursiveListWrappedName,
      toDefinition testTypeUnionPolymorphicRecursiveName,
      toDefinition testTypeUnit,
      toDefinition testTypeUnitName]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

defineType :: String -> TypedTerm Type -> TypedTermDefinition Type
defineType name = define name . firstClassType

-- Type definitions
-- Helper to create fully qualified names within this module
testTypesName :: String -> TypedTerm Name
--testTypesName localName = name $ "test." <> localName -- TODO: restore the test namespace, which is distinct from the test sources namespace. There are still tests with raw references to test types, e.g. (var "Person").
testTypesName localName = name localName

-- Additional type utilities for tests

compareStringsType :: TypedTermDefinition Type
compareStringsType = defineType "compareStringsType" $
  T.function T.string T.string

concatType :: TypedTermDefinition Type
concatType = defineType "concatType" $
  T.function T.string $ T.function T.string T.string

eitherStringOrInt8Type :: TypedTermDefinition Type
eitherStringOrInt8Type = defineType "eitherStringOrInt8Type" $
  T.union eitherStringOrInt8TypeName [
    "left">: T.string,
    "right">: Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt8]

eitherStringOrInt8TypeName :: TypedTermDefinition Name
eitherStringOrInt8TypeName = define "eitherStringOrInt8TypeName" $
  testTypesName "EitherStringOrInt8"

exampleProjectionType :: TypedTermDefinition Type
exampleProjectionType = defineType "exampleProjectionType" $
  T.function (Core.typeVariable testTypePersonName) T.string

listOfInt16sType :: TypedTermDefinition Type
listOfInt16sType = defineType "listOfInt16sType" $
  T.list T.int16

listOfInt8sType :: TypedTermDefinition Type
listOfInt8sType = defineType "listOfInt8sType" $
  T.list (Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt8)

listOfListsOfStringsType :: TypedTermDefinition Type
listOfListsOfStringsType = defineType "listOfListsOfStringsType" $
  T.list $ T.list T.string

listOfSetOfStringsType :: TypedTermDefinition Type
listOfSetOfStringsType = defineType "listOfSetOfStringsType" $
  T.list $ T.set T.string

listOfStringsType :: TypedTermDefinition Type
listOfStringsType = defineType "listOfStringsType" $
  T.list T.string

mapOfStringsToIntsType :: TypedTermDefinition Type
mapOfStringsToIntsType = defineType "mapOfStringsToIntsType" $
  T.map T.string T.int32

optionalInt16Type :: TypedTermDefinition Type
optionalInt16Type = defineType "optionalInt16Type" $
  T.optional T.int16

optionalInt8Type :: TypedTermDefinition Type
optionalInt8Type = defineType "optionalInt8Type" $
  T.optional (Core.typeLiteral $ Core.literalTypeInteger Core.integerTypeInt8)

optionalStringType :: TypedTermDefinition Type
optionalStringType = defineType "optionalStringType" $
  T.optional T.string

setOfStringsType :: TypedTermDefinition Type
setOfStringsType = defineType "setOfStringsType" $
  T.set T.string

stringOrIntName :: TypedTermDefinition Name
stringOrIntName = define "stringOrIntName" $
  testTypesName "StringOrInt"

stringOrIntType :: TypedTermDefinition Type
stringOrIntType = defineType "stringOrIntType" $
  T.union stringOrIntName [
    "left">: T.string,
    "right">: T.int32]

-- | Regression fixture for #740's encoder counterpart: a parametric record whose own
-- type parameter will be instantiated with a type application (see
-- testTypeNestedTypeApplication below), so encodeType's _Type_application arm sees a
-- type application whose ARGUMENT is itself a type application.
testTypeBox :: TypedTermDefinition Type
testTypeBox = defineType "testTypeBox" $
  T.forAll "a" $ T.record testTypeBoxName [
    "value">: T.variable "a"]

testTypeBoxName :: TypedTermDefinition Name
testTypeBoxName = define "testTypeBoxName" $
  testTypesName "Box"

testTypeBuddyListA :: TypedTermDefinition Type
testTypeBuddyListA = defineType "testTypeBuddyListA" $
  T.forAll "a" $ T.record (testTypeBuddyListAName) [
    "head">: T.variable "a",
    "tail">: T.optional $
      T.apply (Core.typeVariable $ testTypeBuddyListBName) (T.variable "a")]

-- Type name definitions
testTypeBuddyListAName :: TypedTermDefinition Name
testTypeBuddyListAName = define "testTypeBuddyListAName" $
  testTypesName "BuddyListA"

testTypeBuddyListB :: TypedTermDefinition Type
testTypeBuddyListB = defineType "testTypeBuddyListB" $
  T.forAll "a" $ T.record (testTypeBuddyListBName) [
    "head">: T.variable "a",
    "tail">: T.optional $
      T.apply (Core.typeVariable $ testTypeBuddyListAName) (T.variable "a")]

testTypeBuddyListBName :: TypedTermDefinition Name
testTypeBuddyListBName = define "testTypeBuddyListBName" $
  testTypesName "BuddyListB"

testTypeComparison :: TypedTermDefinition Type
testTypeComparison = defineType "testTypeComparison" $
  T.union (testTypeComparisonName) [
    "lessThan">: T.unit,
    "equalTo">: T.unit,
    "greaterThan">: T.unit]

testTypeComparisonName :: TypedTermDefinition Name
testTypeComparisonName = define "testTypeComparisonName" $
  testTypesName "Comparison"

testTypeEither :: TypedTermDefinition Type
testTypeEither = defineType "testTypeEither" $
  T.forAll "a" $ T.forAll "b" $ T.union testTypeEitherName [
    "left">: T.variable "a",
    "right">: T.variable "b"]

testTypeEitherName :: TypedTermDefinition Name
testTypeEitherName = define "testTypeEitherName" $
  testTypesName "Either"

testTypeHydraLiteralType :: TypedTermDefinition Type
testTypeHydraLiteralType = defineType "testTypeHydraLiteralType" $
  T.union testTypeHydraLiteralTypeName [
    "boolean">: T.boolean,
    "string">: T.string]

testTypeHydraLiteralTypeName :: TypedTermDefinition Name
testTypeHydraLiteralTypeName = define "testTypeHydraLiteralTypeName" $
  testTypesName "HydraLiteralType"

testTypeHydraType :: TypedTermDefinition Type
testTypeHydraType = defineType "testTypeHydraType" $
  T.union testTypeHydraTypeName [
    "literal">: Core.typeVariable testTypeHydraLiteralTypeName,
    "list">: Core.typeVariable testTypeHydraTypeName]

testTypeHydraTypeName :: TypedTermDefinition Name
testTypeHydraTypeName = define "testTypeHydraTypeName" $
  testTypesName "HydraType"

testTypeIntList :: TypedTermDefinition Type
testTypeIntList = defineType "testTypeIntList" $
  T.record testTypeIntListName [
    "head">: T.int32,
    "tail">: T.optional $ Core.typeVariable testTypeIntListName]

testTypeIntListName :: TypedTermDefinition Name
testTypeIntListName = define "testTypeIntListName" $
  testTypesName "IntList"

testTypeLatLon :: TypedTermDefinition Type
testTypeLatLon = defineType "testTypeLatLon" $
  T.record testTypeLatLonName [
    "lat">: T.float32,
    "lon">: T.float32]

testTypeLatLonName :: TypedTermDefinition Name
testTypeLatLonName = define "testTypeLatLonName" $
  testTypesName "LatLon"

testTypeLatLonPoly :: TypedTermDefinition Type
testTypeLatLonPoly = defineType "testTypeLatLonPoly" $
  T.forAll "a" $ T.record testTypeLatLonPolyName [
    "lat">: T.variable "a",
    "lon">: T.variable "a"]

testTypeLatLonPolyName :: TypedTermDefinition Name
testTypeLatLonPolyName = define "testTypeLatLonPolyName" $
  testTypesName "LatLonPoly"

testTypeList :: TypedTermDefinition Type
testTypeList = defineType "testTypeList" $
  T.forAll "a" $ T.record testTypeListName [
    "head">: T.variable "a",
    "tail">: T.optional $
      T.apply (Core.typeVariable testTypeListName) (T.variable "a")]

testTypeListName :: TypedTermDefinition Name
testTypeListName = define "testTypeListName" $
  testTypesName "List"

testTypeName :: TypedTermDefinition Name
testTypeName = define "testTypeName" $
  testTypesName "Test"

-- | Regression fixture for #740's encoder counterpart: a record field whose type is a
-- type application whose own argument is itself a type application (Box (Box string)),
-- the minimal repro reported on #740 -- encodeType's/encodeTypeNamed's _Type_application
-- arm wrapped the recursive encoder reference in a bare Application instead of an
-- explicit TypeApplication (mirroring the decoder's pre-fix bug), so eta-expansion for a
-- target lacking partialApplication (Java) padded it with untyped wrapper lambdas.
testTypeNestedTypeApplication :: TypedTermDefinition Type
testTypeNestedTypeApplication = defineType "testTypeNestedTypeApplication" $
  T.record testTypeNestedTypeApplicationName [
    "nested">: T.apply (Core.typeVariable testTypeBoxName) (T.apply (Core.typeVariable testTypeBoxName) T.string)]

testTypeNestedTypeApplicationName :: TypedTermDefinition Name
testTypeNestedTypeApplicationName = define "testTypeNestedTypeApplicationName" $
  testTypesName "NestedTypeApplication"

testTypeNumber :: TypedTermDefinition Type
testTypeNumber = defineType "testTypeNumber" $
  T.union testTypeNumberName [
    "int">: T.int32,
    "float">: T.float32]

testTypeNumberName :: TypedTermDefinition Name
testTypeNumberName = define "testTypeNumberName" $
  testTypesName "Number"

testTypePerson :: TypedTermDefinition Type
testTypePerson = defineType "testTypePerson" $
  T.record testTypePersonName [
    "firstName">: T.string,
    "lastName">: T.string,
    "age">: T.int32]

testTypePersonName :: TypedTermDefinition Name
testTypePersonName = define "testTypePersonName" $
  testTypesName "Person"

testTypePersonOrSomething :: TypedTermDefinition Type
testTypePersonOrSomething = defineType "testTypePersonOrSomething" $
  T.forAll "a" $ T.union testTypePersonOrSomethingName [
    "person">: Core.typeVariable testTypePersonName,
    "other">: T.variable "a"]

testTypePersonOrSomethingName :: TypedTermDefinition Name
testTypePersonOrSomethingName = define "testTypePersonOrSomethingName" $
  testTypesName "PersonOrSomething"

testTypePoint :: TypedTermDefinition Type
testTypePoint = defineType "testTypePoint" $
  T.record testTypePointName [
    "x">: T.int32,
    "y">: T.int32]

testTypePointName :: TypedTermDefinition Name
testTypePointName = define "testTypePointName" $
  testTypesName "Point"

testTypePolymorphicWrapper :: TypedTermDefinition Type
testTypePolymorphicWrapper = defineType "testTypePolymorphicWrapper" $
  T.forAll "a" $ Core.typeWrap (T.list $ T.variable "a")

testTypePolymorphicWrapperName :: TypedTermDefinition Name
testTypePolymorphicWrapperName = define "testTypePolymorphicWrapperName" $
  testTypesName "PolymorphicWrapper"

testTypeSimpleNumber :: TypedTermDefinition Type
testTypeSimpleNumber = defineType "testTypeSimpleNumber" $
  T.union testTypeSimpleNumberName [
    "int">: T.int32,
    "float">: T.float32]

testTypeSimpleNumberName :: TypedTermDefinition Name
testTypeSimpleNumberName = define "testTypeSimpleNumberName" $
  testTypesName "SimpleNumber"

testTypeStringAlias :: TypedTermDefinition Type
testTypeStringAlias = defineType "testTypeStringAlias" $
  Core.typeWrap T.string

testTypeStringAliasName :: TypedTermDefinition Name
testTypeStringAliasName = define "testTypeStringAliasName" $
  testTypesName "StringAlias"

testTypeSymmetricTriple :: TypedTermDefinition Type
testTypeSymmetricTriple = defineType "testTypeSymmetricTriple" $
  T.forAlls ["v", "e"] $ T.wrap testTypeSymmetricTripleName $
    T.applys (Core.typeVariable testTypeTripleName) [T.variable "v", T.variable "e", T.variable "v"]

testTypeSymmetricTripleName :: TypedTermDefinition Name
testTypeSymmetricTripleName = define "testTypeSymmetricTripleName" $
  testTypesName "SymmetricTriple"

testTypeTimestamp :: TypedTermDefinition Type
testTypeTimestamp = defineType "testTypeTimestamp" $
  T.union testTypeTimestampName [
    "unixTimeMillis">: T.uint64,
    "date">: T.string]

testTypeTimestampName :: TypedTermDefinition Name
testTypeTimestampName = define "testTypeTimestampName" $
  testTypesName "Timestamp"

testTypeTriple :: TypedTermDefinition Type
testTypeTriple = defineType "testTypeTriple" $
  T.forAll "a" $ T.forAll "b" $ T.forAll "c" $ T.record testTypeTripleName [
    "first">: T.variable "a",
    "second">: T.variable "b",
    "third">: T.variable "c"]

testTypeTripleName :: TypedTermDefinition Name
testTypeTripleName = define "testTypeTripleName" $
  testTypesName "Triple"

testTypeUnionMonomorphic :: TypedTermDefinition Type
testTypeUnionMonomorphic = defineType "testTypeUnionMonomorphic" $
  T.union testTypeUnionMonomorphicName [
    "bool">: T.boolean,
    "string">: T.string,
    "unit">: T.unit]

testTypeUnionMonomorphicName :: TypedTermDefinition Name
testTypeUnionMonomorphicName = define "testTypeUnionMonomorphicName" $
  testTypesName "UnionMonomorphic"

testTypeUnionPolymorphicRecursive :: TypedTermDefinition Type
testTypeUnionPolymorphicRecursive = defineType "testTypeUnionPolymorphicRecursive" $
  T.forAll "a" $ T.union testTypeUnionPolymorphicRecursiveName [
    "bool">: T.boolean,
    "value">: T.variable "a",
    "other">: T.apply (Core.typeVariable testTypeUnionPolymorphicRecursiveName) (T.variable "a")]

testTypeUnionPolymorphicRecursiveName :: TypedTermDefinition Name
testTypeUnionPolymorphicRecursiveName = define "testTypeUnionPolymorphicRecursiveName" $
  testTypesName "UnionPolymorphicRecursive"

-- | Regression fixture for #740: a union type which is both parametric and
-- self-referential where the recursive variant is CONTAINER-WRAPPED
-- (list<Self<a>>) rather than a bare self-application (Self<a>, as in
-- testTypeUnionPolymorphicRecursive above). Per #740's bisection, only this
-- container-wrapped shape triggers the decoder-emission bug (hydra-java coder
-- fails with UntypedLambda); the bare-application shape above does not. The
-- kernel corpus had no recursive parametric union of any shape before #740's
-- investigation added testTypeUnionPolymorphicRecursive, and neither shape by
-- itself is a substitute for the other as a regression fixture.
testTypeUnionPolymorphicRecursiveListWrapped :: TypedTermDefinition Type
testTypeUnionPolymorphicRecursiveListWrapped = defineType "testTypeUnionPolymorphicRecursiveListWrapped" $
  T.forAll "a" $ T.union testTypeUnionPolymorphicRecursiveListWrappedName [
    "single">: T.variable "a",
    "multiple">: T.list (T.apply (Core.typeVariable testTypeUnionPolymorphicRecursiveListWrappedName) (T.variable "a"))]

testTypeUnionPolymorphicRecursiveListWrappedName :: TypedTermDefinition Name
testTypeUnionPolymorphicRecursiveListWrappedName = define "testTypeUnionPolymorphicRecursiveListWrappedName" $
  testTypesName "UnionPolymorphicRecursiveListWrapped"

testTypeUnit :: TypedTermDefinition Type
testTypeUnit = defineType "testTypeUnit" $
  T.record testTypeUnitName []

testTypeUnitName :: TypedTermDefinition Name
testTypeUnitName = define "testTypeUnitName" $
  testTypesName "Unit"

