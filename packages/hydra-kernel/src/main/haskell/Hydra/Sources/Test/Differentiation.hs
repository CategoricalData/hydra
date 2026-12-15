{-# LANGUAGE FlexibleContexts #-}

-- | Test cases for automatic differentiation
module Hydra.Sources.Test.Differentiation where

-- Standard imports for shallow DSL tests
import Hydra.Kernel
import Hydra.Core.Overlay.Haskell.Dsl.Terms (ToPrimName(..))
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                 as Testing
import Hydra.Sources.Kernel.Types.All
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core          as Core
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms      as Phantoms hiding ((++))
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types         as T
import qualified Hydra.Sources.Test.TestGraph as TestGraph
import qualified Hydra.Sources.Test.TestTerms as TestTerms
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Data.List                    as L
import qualified Data.Map                     as M

import Hydra.Core.Testing
import qualified Hydra.Sources.Kernel.Terms.Differentiation as Diff
import qualified Hydra.Sources.Kernel.Terms.Variables as Variables
import qualified Hydra.Sources.Kernel.Terms.Print.Core as PrintCore
import qualified Hydra.Core.Dsl.Lib.Eithers as Eithers
import qualified Hydra.Core.Dsl.Lib.Literals as Literals
import qualified Hydra.Core.Dsl.Lib.Strings  as Strings
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms         as Terms
import qualified Hydra.Core.Overlay.Haskell.Lib.Math              as Math
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims as Prims
import qualified Hydra.Core.Lib.Math as DefMath


ns :: ModuleName
ns = ModuleName "hydra.core.test.differentiation"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> ([Diff.ns, Variables.ns, PrintCore.ns, ModuleName "hydra.core.reduction", ModuleName "hydra.core.test.testGraph"] ++ kernelTypesModuleNames),
            moduleMetadata = descriptionMetadata ((Just "Test cases for automatic differentiation"))}
  where
    definitions = [Phantoms.toDefinition allTests]

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModule module_

allTests :: TypedTermDefinition TestGroup
allTests = define "allTests" $
    doc "Test cases for automatic differentiation" $
    supergroup "differentiation" [
      basicDiffGroup,
      primitiveDiffGroup,
      binaryDiffGroup,
      chainRuleGroup,
      structuralDiffGroup,
      evalDiffGroup,
      gradientCheckGroup,
      gradientGroup]

-- ============================================================
-- Deep/meta-level helpers (for structural tests that compare term shapes)
-- ============================================================

basicDiffGroup :: TypedTerm TestGroup
basicDiffGroup = subgroup "basic rules" [
    diffCase "variable wrt itself"
      (mkVar "x")
      (f64 1.0),

    diffCase "variable wrt different variable"
      (mkVar "y")
      (f64 0.0),

    diffCase "float64 literal"
      (f64 42.0)
      (f64 0.0),

    diffCase "zero literal"
      (f64 0.0)
      (f64 0.0),

    diffFnCase "identity function"
      (mkLambda "x" (mkVar "x"))
      (mkLambda "x" (f64 1.0)),

    diffFnCase "constant function"
      (mkLambda "x" (f64 5.0))
      (mkLambda "x" (f64 0.0)),

    diffFnErrorCase "function derivative of a non-function"
      (f64 5.0),

    diffCase "lambda binding different variable"
      (mkLambda "y" (mkVar "x"))
      (mkLambda "y" (f64 1.0)),

    diffCase "lambda shadowing differentiation variable"
      (mkLambda "x" (mkVar "x"))
      (mkLambda "x" (f64 0.0))]

-- Binary tests: input uses Int32 names (add/mul/sub), output uses Float64 names (addFloat64 etc.)
binaryDiffGroup :: TypedTerm TestGroup
binaryDiffGroup = subgroup "binary primitives" [
    diffCase "add variable to itself"
      (prim2 DefMath.add (mkVar "x") (mkVar "x"))
      (prim2 DefMath.addFloat64 (f64 1.0) (f64 1.0)),

    diffCase "multiply variable by itself"
      (prim2 DefMath.mul (mkVar "x") (mkVar "x"))
      (prim2 DefMath.addFloat64
        (prim2 DefMath.mulFloat64 (mkVar "x") (f64 1.0))
        (prim2 DefMath.mulFloat64 (mkVar "x") (f64 1.0))),

    diffCase "subtract constant from variable"
      (prim2 DefMath.sub (mkVar "x") (f64 5.0))
      (prim2 DefMath.subFloat64 (f64 1.0) (f64 0.0))]

chainRuleGroup :: TypedTerm TestGroup
chainRuleGroup = subgroup "chain rule" [
    diffErrorCase "application of an unknown variable"
      (app1 (mkVar "g") (mkVar "x")),

    diffErrorCase "application of an unknown binary primitive"
      (app1 (app1 (mkVar "g") (mkVar "x")) (mkVar "x")),

    diffErrorCase "application of an unknown curried head"
      (app1 (app1 (mkLambda "y" (mkVar "y")) (mkVar "x")) (mkVar "x")),

    diffErrorCase "error inside a list element"
      (Core.termList $ list [mkVar "x", app1 (mkVar "g") (mkVar "x")]),

    diffCase "application of a lambda"
      (app1 (mkLambda "y" (mkVar "y")) (mkVar "x"))
      (prim2 DefMath.mulFloat64
        (app1 (mkLambda "y" (f64 1.0)) (mkVar "x"))
        (f64 1.0)),

    diffCase "nested sin(cos(x))"
      (prim1 DefMath.sin (prim1 DefMath.cos (mkVar "x")))
      (prim2 DefMath.mulFloat64
        (Core.termApplication $ Core.application
          (Core.termVariable $ encodedName (Prims.primName DefMath.cos))
          (prim1 DefMath.cos (mkVar "x")))
        (prim2 DefMath.mulFloat64
          (Core.termApplication $ Core.application
            (mkLambda "_x" (prim1 DefMath.negateFloat64 (prim1 DefMath.sin (mkVar "_x"))))
            (mkVar "x"))
          (f64 1.0)))]

diffCase :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
diffCase cname input expected =
  universalCase cname
    (showResult (Diff.differentiateTerm @@ mkName "x" @@ input))
    (showTerm expected)

diffErrorCase :: String -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
diffErrorCase cname input =
  universalCase cname
    (showResult (Diff.differentiateTerm @@ mkName "x" @@ input))
    (string errorMarker)

diffFnErrorCase :: String -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
diffFnErrorCase cname input =
  universalCase cname
    (showResult (Diff.differentiateFunction @@ input))
    (string errorMarker)

diffFnCase :: String -> TypedTerm Term -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
diffFnCase cname input expected =
  universalCase cname
    (showResult (Diff.differentiateFunction @@ input))
    (showTerm expected)

-- ============================================================
-- Shallow-level helpers (for eval tests that need reduceTerm)
-- ============================================================

-- Evaluate a derivative: differentiate, substitute x=xVal, reduce
evalDiffCase :: String -> TypedTerm Term -> Double -> Double -> TypedTerm TestCaseWithMetadata
evalDiffCase cname expr xVal expected = roundedEvalDiffCase cname expr xVal expected

evalDiffGroup :: TypedTerm TestGroup
evalDiffGroup = subgroup "evaluate derivatives" [
    evalDiffCase "d/dx(x) at 3.0"
      (mkVar "x")
      3.0 1.0,

    evalDiffCase "d/dx(42.0) at 3.0"
      (f64 42.0)
      3.0 0.0,

    evalDiffCase "d/dx(x+x) at 3.0"
      (prim2 DefMath.add (mkVar "x") (mkVar "x"))
      3.0 2.0,

    evalDiffCase "d/dx(x*x) at 3.0"
      (prim2 DefMath.mul (mkVar "x") (mkVar "x"))
      3.0 6.0,

    evalDiffCase "d/dx(x*x) at 5.0"
      (prim2 DefMath.mul (mkVar "x") (mkVar "x"))
      5.0 10.0,

    evalDiffCase "d/dx(x-5) at 7.0"
      (prim2 DefMath.sub (mkVar "x") (f64 5.0))
      7.0 1.0,

    evalDiffCase "d/dx(sin(x)) at 0.0"
      (prim1 DefMath.sin (mkVar "x"))
      0.0 1.0,

    evalDiffCase "d/dx(sin(x)) at pi/2"
      (prim1 DefMath.sin (mkVar "x"))
      (pi / 2) (cos (pi / 2)),

    evalDiffCase "d/dx(cos(x)) at 1.0"
      (prim1 DefMath.cos (mkVar "x"))
      1.0 (-(sin 1.0)),

    evalDiffCase "d/dx(cos(x)) at pi"
      (prim1 DefMath.cos (mkVar "x"))
      pi (-(sin pi)),

    evalDiffCase "d/dx(exp(x)) at 0.0"
      (prim1 DefMath.exp (mkVar "x"))
      0.0 1.0,

    evalDiffCase "d/dx(exp(x)) at 1.0"
      (prim1 DefMath.exp (mkVar "x"))
      1.0 (exp 1.0),

    evalDiffCase "d/dx(log(x)) at 1.0"
      (prim1 DefMath.log (mkVar "x"))
      1.0 1.0,

    evalDiffCase "d/dx(log(x)) at e"
      (prim1 DefMath.log (mkVar "x"))
      (exp 1.0) (1.0 / exp 1.0),

    evalDiffCase "d/dx(sqrt(x)) at 4.0"
      (prim1 DefMath.sqrt (mkVar "x"))
      4.0 0.25,

    evalDiffCase "d/dx(x^3) at 2.0"
      (prim2 DefMath.pow (mkVar "x") (f64 3.0))
      2.0 12.0,

    evalDiffCase "d/dx(sin(cos(x))) at 0.5"
      (prim1 DefMath.sin (prim1 DefMath.cos (mkVar "x")))
      0.5 (cos (cos 0.5) * (-(sin 0.5))),

    evalDiffCase "d/dx(sin(cos(x))) at 1.0"
      (prim1 DefMath.sin (prim1 DefMath.cos (mkVar "x")))
      1.0 (cos (cos 1.0) * (-(sin 1.0))),

    evalDiffCase "d/dx(exp(sin(x))) at 0.0"
      (prim1 DefMath.exp (prim1 DefMath.sin (mkVar "x")))
      0.0 1.0,

    evalDiffCase "d/dx(x*sin(x)) at pi"
      (prim2 DefMath.mul (mkVar "x") (prim1 DefMath.sin (mkVar "x")))
      pi (sin pi + pi * cos pi)]

-- ============================================================
-- Gradient check: AD vs finite differences
-- ============================================================

f64 :: Double -> TypedTerm Term
f64 d = Core.termLiteral $ Core.literalFloat $ Core.floatValueFloat64 (float64 d)

gradCase :: String -> TypedTerm Term -> [String] -> TypedTerm Term -> TypedTerm TestCaseWithMetadata
gradCase cname input vars expected =
  universalCase cname
    (showResult (Diff.gradient @@ mkName "Gradient" @@ list (fmap mkName vars) @@ input))
    (showTerm expected)

gradientCheckGroup :: TypedTerm TestGroup
gradientCheckGroup = subgroup "gradient check" [
    gradCheck "x^2" (\x -> x * x) (prim2 DefMath.mul (mkVar "x") (mkVar "x")) 2.0,
    gradCheck "sin(x)" sin (prim1 DefMath.sin (mkVar "x")) 1.0,
    gradCheck "exp(x)" exp (prim1 DefMath.exp (mkVar "x")) 0.5,
    gradCheck "x^3" (\x -> x ** 3) (prim2 DefMath.pow (mkVar "x") (f64 3.0)) 1.5,
    gradCheck "log(x)" log (prim1 DefMath.log (mkVar "x")) 2.0,
    gradCheck "cos(x)" cos (prim1 DefMath.cos (mkVar "x")) 1.0,
    gradCheck "sin(cos(x))" (\x -> sin (cos x)) (prim1 DefMath.sin (prim1 DefMath.cos (mkVar "x"))) 1.0,
    gradCheck "x*sin(x)" (\x -> x * sin x) (prim2 DefMath.mul (mkVar "x") (prim1 DefMath.sin (mkVar "x"))) 2.0]
  where
    h :: Double
    h = 1.0e-6

    gradDigits :: Int
    gradDigits = 5

    gradCheck :: String -> (Double -> Double) -> TypedTerm Term -> Double -> TypedTerm TestCaseWithMetadata
    gradCheck cname hsFn expr xVal = evalCase cname adResult fdResult
      where
        deriv = unwrapDeriv $ Diff.differentiateTerm @@ mkName "x" @@ expr
        adSubst = Variables.replaceFreeTermVariable @@ mkName "x" @@ f64 xVal @@ deriv
        -- Round the AD result for comparison with finite differences
        adResult = prim2 DefMath.roundFloat64
          (Core.termLiteral $ Core.literalInteger $ Core.integerValueInt32 (int32 gradDigits))
          (retype adSubst)

        fdResult = Terms.float64 (Math.roundFloat64 gradDigits fdVal)
        fdVal = (hsFn (xVal + h) - hsFn (xVal - h)) / (2.0 * h)

-- ============================================================
-- Gradient tests (multi-variable partial derivatives)
-- ============================================================

gradientGroup :: TypedTerm TestGroup
gradientGroup = subgroup "gradient" [
    -- gradient of x+y w.r.t. [x, y] => {x: 1+0, y: 0+1}
    gradCase "add two variables"
      (prim2 DefMath.addFloat64 (mkVar "x") (mkVar "y"))
      ["x", "y"]
      (mkRecord "Gradient"
        [ ("x", prim2 DefMath.addFloat64 (f64 1.0) (f64 0.0))
        , ("y", prim2 DefMath.addFloat64 (f64 0.0) (f64 1.0))
        ]),

    -- gradient of x*y w.r.t. [x, y] => {x: x*0+y*1, y: x*1+y*0}
    gradCase "product of two variables"
      (prim2 DefMath.mulFloat64 (mkVar "x") (mkVar "y"))
      ["x", "y"]
      (mkRecord "Gradient"
        [ ("x", prim2 DefMath.addFloat64
            (prim2 DefMath.mulFloat64 (mkVar "x") (f64 0.0))
            (prim2 DefMath.mulFloat64 (mkVar "y") (f64 1.0)))
        , ("y", prim2 DefMath.addFloat64
            (prim2 DefMath.mulFloat64 (mkVar "x") (f64 1.0))
            (prim2 DefMath.mulFloat64 (mkVar "y") (f64 0.0)))
        ]),

    -- gradient of x w.r.t. [x, y] => {x: 1.0, y: 0.0}
    gradCase "single variable partial"
      (mkVar "x")
      ["x", "y"]
      (mkRecord "Gradient" [("x", f64 1.0), ("y", f64 0.0)]),

    -- gradient of constant w.r.t. [x, y] => {x: 0.0, y: 0.0}
    gradCase "constant"
      (f64 7.0)
      ["x", "y"]
      (mkRecord "Gradient" [("x", f64 0.0), ("y", f64 0.0)])]

app1 :: TypedTerm Term -> TypedTerm Term -> TypedTerm Term
app1 f a = Core.termApplication $ Core.application f a

mkLambda :: String -> TypedTerm Term -> TypedTerm Term
mkLambda param body = Core.termLambda $ Core.lambda (mkName param) nothing body

mkName :: String -> TypedTerm Name
mkName s = Core.name (string s)

mkRecord :: String -> [(String, TypedTerm Term)] -> TypedTerm Term
mkRecord tname fields = Core.termRecord $ Core.record
  (mkName tname)
  (list [Core.field (mkName fname) val | (fname, val) <- fields])

mkVar :: String -> TypedTerm Term
mkVar s = Core.termVariable $ mkName s

-- Deep-level primitive application (for structural test expectations)
prim1 :: ToPrimName n => n -> TypedTerm Term -> TypedTerm Term
prim1 n arg = Core.termApplication $ Core.application (Core.termVariable $ encodedName $ toPrimName n) arg

prim2 :: ToPrimName n => n -> TypedTerm Term -> TypedTerm Term -> TypedTerm Term
prim2 n a b = Core.termApplication $ Core.application
  (Core.termApplication $ Core.application (Core.termVariable $ encodedName $ toPrimName n) a)
  b

primitiveDiffGroup :: TypedTerm TestGroup
primitiveDiffGroup = subgroup "unary primitives" [
    diffCase "sin of variable"
      (prim1 DefMath.sin (mkVar "x"))
      (prim2 DefMath.mulFloat64
        (Core.termApplication $ Core.application (Core.termVariable $ encodedName (Prims.primName DefMath.cos)) (mkVar "x"))
        (f64 1.0)),

    diffCase "exp of variable"
      (prim1 DefMath.exp (mkVar "x"))
      (prim2 DefMath.mulFloat64
        (Core.termApplication $ Core.application (Core.termVariable $ encodedName (Prims.primName DefMath.exp)) (mkVar "x"))
        (f64 1.0)),

    diffCase "sin of different variable"
      (prim1 DefMath.sin (mkVar "y"))
      (prim2 DefMath.mulFloat64
        (Core.termApplication $ Core.application (Core.termVariable $ encodedName (Prims.primName DefMath.cos)) (mkVar "y"))
        (f64 0.0))]

-- Coerce phantom types
retype :: TypedTerm a -> TypedTerm b
retype (TypedTerm t) = TypedTerm t

roundDigits :: Int
roundDigits = 10

-- Rounded eval case: round both sides to 12 significant digits for cross-platform portability
roundedEvalDiffCase :: String -> TypedTerm Term -> Double -> Double -> TypedTerm TestCaseWithMetadata
roundedEvalDiffCase cname expr xVal expected = evalCase cname input output
  where
    digits = 12
    deriv = unwrapDeriv $ Diff.differentiateTerm @@ mkName "x" @@ expr
    substituted = Variables.replaceFreeTermVariable @@ mkName "x" @@ f64 xVal @@ deriv
    input = prim2 DefMath.roundFloat64
      (Core.termLiteral $ Core.literalInteger $ Core.integerValueInt32 (int32 digits))
      (retype substituted)
    output = Terms.float64 (Math.roundFloat64 digits expected)

-- ============================================================
-- Structural tests
-- ============================================================

showTerm :: TypedTerm Term -> TypedTerm String
showTerm t = PrintCore.term @@ t

-- Print the result of a differentiation: the printed term, or the marker "error" when differentiation fails
showResult :: TypedTerm (Prelude.Either Error Term) -> TypedTerm String
showResult r = Eithers.either ("e" ~> string errorMarker) ("t" ~> PrintCore.term @@ var "t") r

errorMarker :: String
errorMarker = "error"

-- The derivative term of a differentiation that is expected to succeed; a failure becomes a visible non-numeric term
unwrapDeriv :: TypedTerm (Prelude.Either Error Term) -> TypedTerm Term
unwrapDeriv r = Eithers.either
  ("e" ~> Core.termLiteral $ Core.literalString $ string "differentiation failed")
  ("t" ~> var "t")
  r

structuralDiffGroup :: TypedTerm TestGroup
structuralDiffGroup = subgroup "structural" [
    diffCase "list of terms"
      (Core.termList $ list [mkVar "x", f64 5.0])
      (Core.termList $ list [f64 1.0, f64 0.0]),

    diffCase "pair of terms"
      (Core.termPair $ pair (mkVar "x") (f64 5.0))
      (Core.termPair $ pair (f64 1.0) (f64 0.0)),

    diffCase "unit term"
      Core.termUnit
      (f64 0.0)]

-- ============================================================
-- Evaluation tests (shallow level — terms actually get reduced)
-- ============================================================
