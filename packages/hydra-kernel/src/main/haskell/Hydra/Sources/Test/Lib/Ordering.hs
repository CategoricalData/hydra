module Hydra.Sources.Test.Lib.Ordering where

-- Standard imports for term-encoded tests
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                   as Terms
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Data.List                    as L
import qualified Data.Map                     as M

-- Additional imports specific to this file
import Hydra.Core.Testing
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims as Prims
import qualified Hydra.Core.Lib.Equality as DefEquality
import qualified Hydra.Core.Lib.Lists as DefLists
import qualified Hydra.Core.Lib.Maps as DefMaps
import qualified Hydra.Core.Lib.Ordering as DefOrdering
import qualified Hydra.Core.Lib.Sets as DefSets
import qualified Data.Scientific as Sci
import qualified Data.ByteString as B


ns :: ModuleName
ns = ModuleName "hydra.core.test.lib.ordering"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [ModuleName "hydra.core.reduction", ModuleName "hydra.core.print.model", ModuleName "hydra.core.model", ModuleName "hydra.core.errors", ModuleName "hydra.core.test.testGraph", ModuleName "hydra.core.testing", ModuleName "hydra.core.util"],
            moduleMetadata = descriptionMetadata (Just "Test cases for hydra.core.lib.ordering primitives")}
  where
    definitions = [Phantoms.toDefinition allTests]

-- Test groups for hydra.core.lib.ordering primitives

allTests :: TypedTermDefinition TestGroup
allTests = definitionInModule module_ "allTests" $
    Phantoms.doc "Test cases for hydra.core.lib.ordering primitives" $
    supergroup "hydra.core.lib.ordering primitives" [
      supergroup "compare" [
        orderingCompare, orderingCompareFloats, orderingCompareFloatTotalOrder, orderingCompareBinary,
        orderingCompareDecimals,
        orderingCompareStrings, orderingCompareLists, orderingCompareSets, orderingCompareMaps],
      supergroup "gt" [orderingGt, orderingGtFloats, orderingGtStrings],
      supergroup "gte" [orderingGte, orderingGteFloats, orderingGteStrings, orderingGteDecimals],
      supergroup "lt" [orderingLt, orderingLtFloats, orderingLtStrings],
      supergroup "lte" [orderingLte, orderingLteFloats, orderingLteStrings, orderingLteDecimals],
      supergroup "max" [orderingMax, orderingMaxStrings, orderingMaxFloats, orderingMaxDecimals],
      supergroup "min" [orderingMin, orderingMinStrings, orderingMinFloats, orderingMinDecimals],
      orderingObjectLevelValues]

orderingCompare :: TypedTerm TestGroup
orderingCompare = subgroup "threeWayClassification" [
  test "less than (int32)" 3 5 "lessThan",
  test "equal (int32)" 5 5 "equalTo",
  test "greater than (int32)" 5 3 "greaterThan"]
  where
    test testName x y resultField = primCaseWithProvisions testName ["threeWayClassification"] DefOrdering.compare [int32 x, int32 y] (injectUnit (name "hydra.core.util.Comparison") resultField)

-- Tests for ordering with float values
orderingCompareFloats :: TypedTerm TestGroup
orderingCompareFloats = subgroup "threeWayClassification" [
  test "less than (float64)" 1.5 2.5 "lessThan",
  test "equal (float64)" 3.14 3.14 "equalTo",
  test "greater than (float64)" 5.0 3.0 "greaterThan",
  test "negative vs positive" (-1.0) 1.0 "lessThan"]
  where
    test testName x y resultField = primCaseWithProvisions testName ["threeWayClassification"] DefOrdering.compare [float64 x, float64 y] (injectUnit (name "hydra.core.util.Comparison") resultField)

-- The IEEE 754 extended total order on floats (docs/specification/ordering-and-equality.md):
-- -Infinity < negative finite < -0.0 < 0.0 < positive finite < Infinity < NaN, with NaN equal to itself.
orderingCompareFloatTotalOrder :: TypedTerm TestGroup
orderingCompareFloatTotalOrder = subgroup "ieee754 total order" [
  test "negative zero before positive zero" negZero posZero "lessThan",
  test "positive zero after negative zero" posZero negZero "greaterThan",
  test "negative zero equal to itself" negZero negZero "equalTo",
  test "infinity before NaN" posInf nan "lessThan",
  test "NaN after infinity" nan posInf "greaterThan",
  test "NaN equal to itself" nan nan "equalTo",
  test "negative infinity before negative finite" negInf (float64 (-1.0)) "lessThan",
  test "negative finite before negative zero" (float64 (-1.0)) negZero "lessThan",
  test "positive finite before infinity" (float64 1.0) posInf "lessThan",
  primCase "sorting a list with every special value yields the total order"
    DefLists.sort
    [list [nan, float64 1.0, negZero, posZero, negInf, posInf, float64 (-1.0)]]
    (list [negInf, float64 (-1.0), negZero, posZero, float64 1.0, posInf, nan])]
  where
    test testName x y resultField = primCase testName DefOrdering.compare [x, y] (injectUnit (name "hydra.core.util.Comparison") resultField)
    nan = float64 (0/0)
    posInf = float64 (1/0)
    negInf = float64 (-1/0)
    negZero = float64 (-0.0)
    posZero = float64 0.0

-- Binary values compare bytewise as unsigned bytes, a proper prefix sorting first.
orderingCompareBinary :: TypedTerm TestGroup
orderingCompareBinary = subgroup "binary bytewise order" [
  test "proper prefix is less" [1] [1, 1] "lessThan",
  test "longer is greater than its prefix" [1, 1] [1] "greaterThan",
  test "larger first byte is greater" [1] [0] "greaterThan",
  test "high byte is greater than low byte (unsigned)" [255] [1] "greaterThan",
  test "equal" [1, 2] [1, 2] "equalTo",
  test "empty is less than non-empty" [] [0] "lessThan"]
  where
    test testName x y resultField = primCase testName DefOrdering.compare [binary (B.pack x), binary (B.pack y)] (injectUnit (name "hydra.core.util.Comparison") resultField)

-- Tests for ordering with decimal values: value first, then scale as tiebreak
-- (numerically equal decimals of different scale are distinct, smaller scale first).
orderingCompareDecimals :: TypedTerm TestGroup
orderingCompareDecimals = subgroup "decimalScaleTiebreak" [
  test "different value" (decimalOf 11 1) (decimalOf 12 1) "lessThan",
  test "same value, same scale" (decimalOf 11 1) (decimalOf 11 1) "equalTo",
  scaleDistinctTest "same value, scale tiebreak" (decimalOf 11 1) (decimalOf 110 2) "lessThan",
  scaleDistinctTest "same value, scale tiebreak (larger scale)" (decimalOf 110 2) (decimalOf 1100 3) "lessThan",
  scaleDistinctTest "same value, scale tiebreak (transitively)" (decimalOf 11 1) (decimalOf 1100 3) "lessThan"]
  where
    test testName x y resultField = primCaseWithProvisions testName ["decimalScaleTiebreak"] DefOrdering.compare [x, y] (injectUnit (name "hydra.core.util.Comparison") resultField)
    scaleDistinctTest testName x y resultField = primCaseWithTagsAndProvisions testName [tag_scaleDistinct] ["decimalScaleTiebreak"] DefOrdering.compare [x, y] (injectUnit (name "hydra.core.util.Comparison") resultField)
    decimalOf coefficient scale = decimal (Sci.scientific coefficient (negate scale))

-- Tests for ordering with string values
orderingCompareStrings :: TypedTerm TestGroup
orderingCompareStrings = subgroup "threeWayClassification" [
  test "less than (lexicographic)" "apple" "banana" "lessThan",
  test "equal (string)" "hello" "hello" "equalTo",
  test "greater than (lexicographic)" "zebra" "apple" "greaterThan",
  test "empty vs non-empty" "" "a" "lessThan",
  test "prefix vs longer" "ab" "abc" "lessThan",
  -- Astral (non-BMP) vs. BMP private-use character (#745): comparing by
  -- UTF-16 code unit instead of code point misorders an astral character
  -- (code point > 0xFFFF, encoded as a surrogate pair starting near 0xD800)
  -- relative to a BMP private-use character (U+E000-FFFF, a single unit).
  test "astral character greater than BMP private-use character" "\127757" "\xE000" "greaterThan"]
  where
    test testName x y resultField = primCaseWithProvisions testName ["threeWayClassification"] DefOrdering.compare [string x, string y] (injectUnit (name "hydra.core.util.Comparison") resultField)

orderingGt :: TypedTerm TestGroup
orderingGt = subgroup "strictGreaterThan" [
  test "greater (int32)" 5 3 true,
  test "equal (int32)" 5 5 false,
  test "less (int32)" 3 5 false]
  where
    test name x y result = primCaseWithProvisions name ["strictGreaterThan"] DefOrdering.gt [int32 x, int32 y] result

orderingGtFloats :: TypedTerm TestGroup
orderingGtFloats = subgroup "strictGreaterThan" [
  test "greater (float64)" 5.0 3.0 true,
  test "equal (float64)" 3.14 3.14 false,
  test "less (float64)" 1.5 2.5 false]
  where
    test name x y result = primCaseWithProvisions name ["strictGreaterThan"] DefOrdering.gt [float64 x, float64 y] result

orderingGtStrings :: TypedTerm TestGroup
orderingGtStrings = subgroup "strictGreaterThan" [
  test "greater (lexicographic)" "zebra" "apple" true,
  test "equal (string)" "hello" "hello" false,
  test "less (string)" "apple" "banana" false,
  -- Code point order (#981): U+FF5E (BMP) < U+1F600 (astral), though UTF-16 code units order them the other way
  test "astral after BMP (code point)" "\128512" "\65374" true]
  where
    test name x y result = primCaseWithProvisions name ["strictGreaterThan"] DefOrdering.gt [string x, string y] result

orderingGte :: TypedTerm TestGroup
orderingGte = subgroup "greaterThanOrEqual" [
  test "greater (int32)" 5 3 true,
  test "equal (int32)" 5 5 true,
  test "less (int32)" 3 5 false]
  where
    test name x y result = primCaseWithProvisions name ["greaterThanOrEqual"] DefOrdering.gte [int32 x, int32 y] result

-- gte on floats/strings/decimals (#749): gte was previously int-only.
orderingGteFloats :: TypedTerm TestGroup
orderingGteFloats = subgroup "greaterThanOrEqual" [
  test "greater (float64)" 5.0 3.0 true,
  test "equal (float64)" 3.14 3.14 true,
  test "less (float64)" 1.5 2.5 false]
  where
    test name x y result = primCaseWithProvisions name ["greaterThanOrEqual"] DefOrdering.gte [float64 x, float64 y] result

orderingGteStrings :: TypedTerm TestGroup
orderingGteStrings = subgroup "greaterThanOrEqual" [
  test "greater (lexicographic)" "zebra" "apple" true,
  test "equal (string)" "hello" "hello" true,
  test "less (string)" "apple" "banana" false]
  where
    test name x y result = primCaseWithProvisions name ["greaterThanOrEqual"] DefOrdering.gte [string x, string y] result

orderingGteDecimals :: TypedTerm TestGroup
orderingGteDecimals = subgroup "greaterThanOrEqual" [
  test "greater (decimal)" (decimalOf 12 1) (decimalOf 11 1) true,
  test "equal, same scale" (decimalOf 11 1) (decimalOf 11 1) true,
  test "equal value, scale tiebreak (smaller scale wins)" (decimalOf 110 2) (decimalOf 11 1) true,
  test "less (decimal)" (decimalOf 11 1) (decimalOf 12 1) false]
  where
    test name x y result = primCaseWithProvisions name ["greaterThanOrEqual"] DefOrdering.gte [x, y] result
    decimalOf coefficient scale = decimal (Sci.scientific coefficient (negate scale))

orderingLt :: TypedTerm TestGroup
orderingLt = subgroup "strictLessThan" [
  test "less (int32)" 3 5 true,
  test "equal (int32)" 5 5 false,
  test "greater (int32)" 5 3 false]
  where
    test name x y result = primCaseWithProvisions name ["strictLessThan"] DefOrdering.lt [int32 x, int32 y] result

orderingLtFloats :: TypedTerm TestGroup
orderingLtFloats = subgroup "strictLessThan" [
  test "less (float64)" 1.5 2.5 true,
  test "equal (float64)" 3.14 3.14 false,
  test "greater (float64)" 5.0 3.0 false]
  where
    test name x y result = primCaseWithProvisions name ["strictLessThan"] DefOrdering.lt [float64 x, float64 y] result

orderingLtStrings :: TypedTerm TestGroup
orderingLtStrings = subgroup "strictLessThan" [
  test "less (lexicographic)" "apple" "banana" true,
  test "equal (string)" "hello" "hello" false,
  test "greater (string)" "zebra" "apple" false,
  -- Code point order (#981): U+FF5E (BMP) < U+1F600 (astral), though UTF-16 code units order them the other way
  test "BMP before astral (code point)" "\65374" "\128512" true,
  test "U+E000 before U+10000 (code point)" "\57344" "\65536" true]
  where
    test name x y result = primCaseWithProvisions name ["strictLessThan"] DefOrdering.lt [string x, string y] result

orderingLte :: TypedTerm TestGroup
orderingLte = subgroup "lessThanOrEqual" [
  test "less (int32)" 3 5 true,
  test "equal (int32)" 5 5 true,
  test "greater (int32)" 5 3 false]
  where
    test name x y result = primCaseWithProvisions name ["lessThanOrEqual"] DefOrdering.lte [int32 x, int32 y] result

-- lte on floats/strings/decimals (#749): lte was previously int-only.
orderingLteFloats :: TypedTerm TestGroup
orderingLteFloats = subgroup "lessThanOrEqual" [
  test "less (float64)" 1.5 2.5 true,
  test "equal (float64)" 3.14 3.14 true,
  test "greater (float64)" 5.0 3.0 false]
  where
    test name x y result = primCaseWithProvisions name ["lessThanOrEqual"] DefOrdering.lte [float64 x, float64 y] result

orderingLteStrings :: TypedTerm TestGroup
orderingLteStrings = subgroup "lessThanOrEqual" [
  test "less (lexicographic)" "apple" "banana" true,
  test "equal (string)" "hello" "hello" true,
  test "greater (string)" "zebra" "apple" false]
  where
    test name x y result = primCaseWithProvisions name ["lessThanOrEqual"] DefOrdering.lte [string x, string y] result

orderingLteDecimals :: TypedTerm TestGroup
orderingLteDecimals = subgroup "lessThanOrEqual" [
  test "less (decimal)" (decimalOf 11 1) (decimalOf 12 1) true,
  test "equal, same scale" (decimalOf 11 1) (decimalOf 11 1) true,
  test "equal value, scale tiebreak (smaller scale wins)" (decimalOf 11 1) (decimalOf 110 2) true,
  test "greater (decimal)" (decimalOf 12 1) (decimalOf 11 1) false]
  where
    test name x y result = primCaseWithProvisions name ["lessThanOrEqual"] DefOrdering.lte [x, y] result
    decimalOf coefficient scale = decimal (Sci.scientific coefficient (negate scale))

orderingMax :: TypedTerm TestGroup
orderingMax = subgroup "returnsLargerOperand" [
  test "first greater (int32)" 5 3 5,
  test "second greater (int32)" 3 5 5,
  test "equal (int32)" 5 5 5]
  where
    test name x y result = primCaseWithProvisions name ["returnsLargerOperand"] DefOrdering.max [int32 x, int32 y] (int32 result)

orderingMaxStrings :: TypedTerm TestGroup
orderingMaxStrings = subgroup "returnsLargerOperand" [
  test "first greater (string)" "zebra" "apple" "zebra",
  test "second greater (string)" "apple" "zebra" "zebra",
  test "equal (string)" "hello" "hello" "hello",
  -- Code point order (#981): U+FF5E (BMP) < U+1F600 (astral), though UTF-16 code units order them the other way
  test "astral larger than BMP (code point)" "\65374" "\128512" "\128512"]
  where
    test name x y result = primCaseWithProvisions name ["returnsLargerOperand"] DefOrdering.max [string x, string y] (string result)

-- max on floats/decimals (#749): max previously had no float variant.
orderingMaxFloats :: TypedTerm TestGroup
orderingMaxFloats = subgroup "returnsLargerOperand" [
  test "first greater (float64)" 5.0 3.0 5.0,
  test "second greater (float64)" 3.0 5.0 5.0,
  test "equal (float64)" 3.14 3.14 3.14]
  where
    test name x y result = primCaseWithProvisions name ["returnsLargerOperand"] DefOrdering.max [float64 x, float64 y] (float64 result)

orderingMaxDecimals :: TypedTerm TestGroup
orderingMaxDecimals = subgroup "returnsLargerOperand" [
  test "first greater (decimal)" (decimalOf 12 1) (decimalOf 11 1) (decimalOf 12 1),
  test "second greater (decimal)" (decimalOf 11 1) (decimalOf 12 1) (decimalOf 12 1)]
  where
    test name x y result = primCaseWithProvisions name ["returnsLargerOperand"] DefOrdering.max [x, y] result
    decimalOf coefficient scale = decimal (Sci.scientific coefficient (negate scale))

orderingMin :: TypedTerm TestGroup
orderingMin = subgroup "returnsSmallerOperand" [
  test "first less (int32)" 3 5 3,
  test "second less (int32)" 5 3 3,
  test "equal (int32)" 5 5 5]
  where
    test name x y result = primCaseWithProvisions name ["returnsSmallerOperand"] DefOrdering.min [int32 x, int32 y] (int32 result)

orderingMinStrings :: TypedTerm TestGroup
orderingMinStrings = subgroup "returnsSmallerOperand" [
  test "first less (string)" "apple" "zebra" "apple",
  test "second less (string)" "zebra" "apple" "apple",
  test "equal (string)" "hello" "hello" "hello"]
  where
    test name x y result = primCaseWithProvisions name ["returnsSmallerOperand"] DefOrdering.min [string x, string y] (string result)

-- min on floats/decimals (#749): min previously had no float variant.
orderingMinFloats :: TypedTerm TestGroup
orderingMinFloats = subgroup "returnsSmallerOperand" [
  test "first less (float64)" 1.5 2.5 1.5,
  test "second less (float64)" 2.5 1.5 1.5,
  test "equal (float64)" 3.14 3.14 3.14]
  where
    test name x y result = primCaseWithProvisions name ["returnsSmallerOperand"] DefOrdering.min [float64 x, float64 y] (float64 result)

orderingMinDecimals :: TypedTerm TestGroup
orderingMinDecimals = subgroup "returnsSmallerOperand" [
  test "first less (decimal)" (decimalOf 11 1) (decimalOf 12 1) (decimalOf 11 1),
  test "second less (decimal)" (decimalOf 12 1) (decimalOf 11 1) (decimalOf 11 1)]
  where
    test name x y result = primCaseWithProvisions name ["returnsSmallerOperand"] DefOrdering.min [x, y] result
    decimalOf coefficient scale = decimal (Sci.scientific coefficient (negate scale))

-- List/set/map ordering (#749): lists are order-sensitive (lexicographic);
-- sets/maps compare by canonical (sorted) element/entry order, independent
-- of construction order — mirrors equalityEqualLists/Sets/Maps above.
orderingCompareLists :: TypedTerm TestGroup
orderingCompareLists = subgroup "threeWayClassification" [
  test "less than (elementwise)" (intList [1, 2]) (intList [1, 3]) "lessThan",
  test "less than (shorter prefix)" (intList [1, 2]) (intList [1, 2, 3]) "lessThan",
  test "equal (list)" (intList [1, 2, 3]) (intList [1, 2, 3]) "equalTo",
  test "greater than (list)" (intList [1, 3]) (intList [1, 2]) "greaterThan"]
  where
    test testName x y resultField = primCaseWithProvisions testName ["threeWayClassification"] DefOrdering.compare [x, y] (injectUnit (name "hydra.core.util.Comparison") resultField)
    intList els = Terms.list (int32 <$> els)

orderingCompareSets :: TypedTerm TestGroup
orderingCompareSets = subgroup "threeWayClassification" [
  test "equal, same construction order" (intSet [1, 2, 3]) (intSet [1, 2, 3]) "equalTo",
  test "equal, different construction order" (intSet [1, 2, 3]) (intSet [3, 2, 1]) "equalTo",
  test "less than (canonical order)" (intSet [1, 2]) (intSet [1, 3]) "lessThan",
  test "greater than (canonical order)" (intSet [1, 3]) (intSet [1, 2]) "greaterThan",
  test "empty set is less than a non-empty set" (intSet []) (intSet [1]) "lessThan",
  test "a set whose canonical sequence extends another's is greater" (intSet [1, 2, 3]) (intSet [1, 2]) "greaterThan",
  test "comparison is by canonical sequence, not size" (intSet [1, 3]) (intSet [1, 2, 3]) "greaterThan"]
  where
    test testName x y resultField = primCaseWithProvisions testName ["threeWayClassification"] DefOrdering.compare [x, y] (injectUnit (name "hydra.core.util.Comparison") resultField)
    intSet els = Terms.set (int32 <$> els)

orderingCompareMaps :: TypedTerm TestGroup
orderingCompareMaps = subgroup "threeWayClassification" [
  test "equal, same insertion order"
    (intMap [(1, 10), (2, 20)]) (intMap [(1, 10), (2, 20)]) "equalTo",
  test "equal, different insertion order"
    (intMap [(1, 10), (2, 20)]) (intMap [(2, 20), (1, 10)]) "equalTo",
  test "less than (by key)" (intMap [(1, 10)]) (intMap [(2, 10)]) "lessThan",
  test "less than (by value, same key)" (intMap [(1, 10)]) (intMap [(1, 20)]) "lessThan"]
  where
    test testName x y resultField = primCaseWithProvisions testName ["threeWayClassification"] DefOrdering.compare [x, y] (injectUnit (name "hydra.core.util.Comparison") resultField)
    intMap pairs = Terms.map $ Phantoms.map $ M.fromList [(int32 k, int32 v) | (k, v) <- pairs]

-- Object-level values (#848): the interpreter compares union values in the declared order of their variants, and
-- ignores annotations at every depth. The Number test type declares its variants as [int, float], the opposite of
-- name order, so each case below would come out differently under name order.
orderingObjectLevelValues :: TypedTerm TestGroup
orderingObjectLevelValues = supergroup "object-level values" [
  subgroup "declared variant order" [
    primCase "compare: an earlier variant is less" DefOrdering.compare [numInt 1, numFloat 100] (comparison "lessThan"),
    primCase "compare: a later variant is greater" DefOrdering.compare [numFloat 100, numInt 1] (comparison "greaterThan"),
    primCase "compare: the same variant compares by payload" DefOrdering.compare [numInt 2, numInt 1]
      (comparison "greaterThan"),
    primCase "max picks the later variant" DefOrdering.max [numFloat 100, numInt 1] (numFloat 100),
    primCase "lists.sort sorts by declared order" DefLists.sort [Terms.list [numFloat 100, numInt 1]]
      (Terms.list [numInt 1, numFloat 100]),
    primCase "sets.toList lists elements in declared order" DefSets.toList [Terms.set [numFloat 100, numInt 1]]
      (Terms.list [numInt 1, numFloat 100]),
    primCase "maps.keys lists keys in declared order" DefMaps.keys
      [Terms.map $ Phantoms.map $ M.fromList [(numFloat 100, int32 0), (numInt 1, int32 0)]]
      (Terms.list [numInt 1, numFloat 100])],
  subgroup "annotations are ignored" [
    primCase "equal ignores a nested annotation" DefEquality.equal [Terms.list [noted (int32 1)], Terms.list [int32 1]]
      (boolean True),
    primCase "compare ignores a nested annotation" DefOrdering.compare
      [Terms.list [noted (int32 1)], Terms.list [int32 1]] (comparison "equalTo"),
    primCase "a map key with a nested annotation is the same key" DefMaps.size
      [Terms.primitive DefMaps.insert @@ Terms.list [int32 1] @@ int32 2
        @@ (Terms.map $ Phantoms.map $ M.fromList [(Terms.list [noted (int32 1)], int32 0)])]
      (int32 1),
    primCase "map keys are stored without annotations" DefMaps.keys
      [Terms.map $ Phantoms.map $ M.fromList [(Terms.list [noted (int32 1)], int32 0)]]
      (Terms.list [Terms.list [int32 1]]),
    primCase "set elements are stored without annotations" DefSets.toList [Terms.set [Terms.list [noted (int32 1)]]]
      (Terms.list [Terms.list [int32 1]])]]
  where
    numInt n = inject (name "Number") "int" (int32 n)
    numFloat f = inject (name "Number") "float" (float32 f)
    comparison = injectUnit (name "hydra.core.util.Comparison")
    noted = annots (Phantoms.map (M.fromList [(Core.nameLift (Name "note"), string "hello")]))
