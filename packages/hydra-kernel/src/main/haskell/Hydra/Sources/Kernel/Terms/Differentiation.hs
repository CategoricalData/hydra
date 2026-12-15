module Hydra.Sources.Kernel.Terms.Differentiation where

-- Standard imports for kernel terms modules
import Hydra.Kernel
import qualified Hydra.Core.Dsl.Paths    as Paths
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations       as Annotations
import qualified Hydra.Core.Dsl.Ast          as Ast
import qualified Hydra.Core.Overlay.Haskell.Bootstrap         as Bootstrap
import qualified Hydra.Core.Dsl.Coders       as Coders
import qualified Hydra.Core.Dsl.Errors       as Error
import qualified Hydra.Core.Dsl.Util      as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core         as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph        as Graph
import qualified Hydra.Core.Dsl.Json.Model         as Json
import qualified Hydra.Core.Dsl.Lib.Chars    as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers  as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality as Equality
import qualified Hydra.Core.Dsl.Lib.Lists    as Lists
import qualified Hydra.Core.Dsl.Lib.Literals as Literals
import qualified Hydra.Core.Dsl.Lib.Logic    as Logic
import qualified Hydra.Core.Dsl.Lib.Maps     as Maps
import qualified Hydra.Core.Dsl.Lib.Math     as Math
import qualified Hydra.Core.Dsl.Lib.Optionals   as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs    as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets     as Sets
import qualified Hydra.Core.Dsl.Lib.Strings  as Strings
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals          as Literals
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes      as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base         as MetaBase
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms        as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types        as MetaTypes
import qualified Hydra.Core.Dsl.Packaging       as Packaging
import qualified Hydra.Core.Dsl.Parsing      as Parsing
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms     as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims             as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular           as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing      as Testing
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms             as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests             as Tests
import qualified Hydra.Core.Dsl.Topology     as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types             as Types
import qualified Hydra.Core.Dsl.Typing       as Typing
import qualified Hydra.Core.Dsl.Util         as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants     as Variants
import           Hydra.Sources.Kernel.Types.All
import           Prelude hiding ((++))
import qualified Data.Int                    as I
import qualified Data.List                   as L
import qualified Data.Map                    as M
import qualified Data.Set                    as S
import qualified Data.Maybe                  as Y

-- Deep (program-constructing) DSLs
import qualified Hydra.Core.Overlay.Haskell.Dsl.Deep.Lib.Math as DeepMath
import qualified Hydra.Core.Overlay.Haskell.Dsl.Deep.Core     as DeepCore

import qualified Hydra.Sources.Kernel.Terms.Strip as Strip
import qualified Hydra.Sources.Kernel.Terms.Variables as Variables
import qualified Hydra.Core.Lib.Math as DefMath


ns :: ModuleName
ns = ModuleName "hydra.core.differentiation"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> ([Strip.ns, Variables.ns] L.++ kernelTypesModuleNames),
            moduleMetadata = Bootstrap.descriptionMetadata (Just "Source-to-source automatic differentiation for Float64 terms.")}
  where
    definitions = [
      toDefinition differentiateBinary,
      toDefinition differentiateFunction,
      toDefinition differentiateTerm,
      toDefinition gradient,
      toDefinition primitiveDerivative]

-- | Differentiate a binary primitive application.
--   bfname is the primitive name, a and b are the two arguments,
--   da and db are their derivatives with respect to x.
--   Returns d/dx(bfname(a, b)).
differentiateBinary :: TypedTermDefinition (Name -> Term -> Term -> Term -> Term -> Prelude.Either Error Term)
differentiateBinary = define "differentiateBinary" $
  doc "Differentiate a binary primitive application given both arguments and their derivatives" $
  "bfname" ~> "a" ~> "b" ~> "da" ~> "db" ~>
    -- d/dx(a + b) = da + db (both Int32 and Float64 names)
    Logic.ifElse (Logic.or (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.add)))
                           (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.addFloat64))))
        (right $ DeepMath.addFloat64 (var "da") (var "db")) $
      -- d/dx(a - b) = da - db
      Logic.ifElse (Logic.or (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.sub)))
                             (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.subFloat64))))
        (right $ DeepMath.subFloat64 (var "da") (var "db")) $
      -- d/dx(a * b) = a*db + b*da  (product rule)
      Logic.ifElse (Logic.or (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.mul)))
                             (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.mulFloat64))))
        (right $ DeepMath.addFloat64
          (DeepMath.mulFloat64 (var "a") (var "db"))
          (DeepMath.mulFloat64 (var "b") (var "da"))) $
      -- d/dx(a ^ b) = a^b * (b*da/a + db*ln(a))  (general power rule)
      Logic.ifElse (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.pow)))
        (right $ DeepMath.mulFloat64
          (DeepMath.pow (var "a") (var "b"))
          (DeepMath.addFloat64
            (DeepMath.mulFloat64 (var "db") (DeepMath.log (var "a")))
            (DeepMath.mulFloat64
              (DeepMath.mulFloat64 (var "b") (var "da"))
              (DeepMath.pow (var "a") (f64 (-1.0)))))) $
      -- d/dx(atan2(a, b)) = (b*da - a*db) / (a^2 + b^2)
      Logic.ifElse (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.atan2)))
        (right $ DeepMath.mulFloat64
          (DeepMath.subFloat64
            (DeepMath.mulFloat64 (var "b") (var "da"))
            (DeepMath.mulFloat64 (var "a") (var "db")))
          (DeepMath.pow
            (DeepMath.addFloat64
              (DeepMath.mulFloat64 (var "a") (var "a"))
              (DeepMath.mulFloat64 (var "b") (var "b")))
            (f64 (-1.0)))) $
      -- d/dx(logBase(a, b)) = d/dx(ln(b)/ln(a))
      -- = (da*ln(b) is wrong)... use: logBase(a,b) = ln(b)/ln(a)
      -- d/dx = (ln(a)*db/b - ln(b)*da/a) / (ln(a))^2
      Logic.ifElse (Equality.equal (var "bfname") (encodedName (Prims.primName DefMath.logBase)))
        (right $ DeepMath.mulFloat64
          (DeepMath.subFloat64
            (DeepMath.mulFloat64
              (DeepMath.log (var "a"))
              (DeepMath.mulFloat64 (var "db") (DeepMath.pow (var "b") (f64 (-1.0)))))
            (DeepMath.mulFloat64
              (DeepMath.log (var "b"))
              (DeepMath.mulFloat64 (var "da") (DeepMath.pow (var "a") (f64 (-1.0))))))
          (DeepMath.pow
            (DeepMath.mulFloat64 (DeepMath.log (var "a")) (DeepMath.log (var "a")))
            (f64 (-1.0)))) $
      -- Unknown binary primitive: no derivative is known
      left (Error.errorOther $ Error.otherError $ Strings.concat $ list [
        string "differentiateBinary: no derivative known for binary primitive ",
        Core.unName (var "bfname")])

-- | Differentiate a function term (Float64 -> Float64) with respect to its parameter.
--   Given a lambda \x -> body, returns a lambda \x -> d(body)/dx.
--   A term that is not a function is an error.
differentiateFunction :: TypedTermDefinition (Term -> Prelude.Either Error Term)
differentiateFunction = define "differentiateFunction" $
  doc "Differentiate a function term (Float64 -> Float64) with respect to its parameter" $
  "term" ~>
  match _Term (var "term")
    (Just $ left (Error.errorOther $ Error.otherError $ string "differentiateFunction: not a function term")) [
    _Term_annotated>>: "at" ~>
      differentiateFunction @@ Core.annotatedTermBody (var "at"),
    _Term_lambda>>: "l" ~>
      "paramName" <~ Core.lambdaParameter (var "l") $
      "body" <~ Core.lambdaBody (var "l") $
      Eithers.map
        ("dbody" ~> DeepCore.lambdaTyped
          (var "paramName")
          (Core.lambdaDomain $ var "l")
          (var "dbody"))
        (differentiateTerm @@ var "paramName" @@ var "body")]

-- | The error for an application whose head is neither a known primitive nor a lambda.
unknownHead :: TypedTerm (Prelude.Either Error Term)
unknownHead = left (Error.errorOther $ Error.otherError $
  string "differentiateTerm: application head is not a variable or a lambda")

-- | Differentiate a term with respect to a named variable.
--   Implements the standard rules of differential calculus as a source-to-source
--   transformation on Hydra terms. An application whose head is neither a known
--   primitive nor a lambda has no known derivative and is an error.
differentiateTerm :: TypedTermDefinition (Name -> Term -> Prelude.Either Error Term)
differentiateTerm = define "differentiateTerm" $
  doc "Differentiate a term with respect to a named variable" $
  "dx" ~> "term" ~>
  match _Term (var "term") Nothing [
    -- Variable: d/dx(x) = 1.0, d/dx(y) = 0.0
    _Term_variable>>: "v" ~>
      right $ Logic.ifElse (Equality.equal (var "v") (var "dx"))
        (f64 1.0)
        (f64 0.0),

    -- Literal: d/dx(c) = 0.0
    _Term_literal>>: constant $ right $ f64 0.0,

    -- Application: handle primitive functions and the lambda chain rule
    _Term_application>>: "app" ~>
      "func" <~ Core.applicationFunction (var "app") $
      "arg" <~ Core.applicationArgument (var "app") $
      match _Term (var "func") (Just $ unknownHead) [
        _Term_variable>>: "fname" ~>
          -- Check if this is a known unary primitive
          optCases (primitiveDerivative @@ var "fname")
            -- Not a known primitive: no derivative is known
            (left (Error.errorOther $ Error.otherError $ Strings.concat $ list [
              string "differentiateTerm: no derivative known for function ",
              Core.unName (var "fname")]))
            -- Known unary primitive: chain rule f(g(x))' = f'(g(x)) * g'(x)
            ("derivTerm" ~>
              Eithers.map
                ("darg" ~> DeepMath.mulFloat64
                  (Core.termApplication $ Core.application (var "derivTerm") (var "arg"))
                  (var "darg"))
                (differentiateTerm @@ var "dx" @@ var "arg")),
        -- Partially applied binary primitive: f a b => handle add, mul, sub, pow, etc.
        _Term_application>>: "innerApp" ~>
          "innerFunc" <~ Core.applicationFunction (var "innerApp") $
          "innerArg" <~ Core.applicationArgument (var "innerApp") $
          match _Term (var "innerFunc") (Just $ unknownHead) [
            _Term_variable>>: "bfname" ~>
              -- Binary primitive detected: innerFunc innerArg arg = bfname(innerArg, arg)
              "dinner" <<~ differentiateTerm @@ var "dx" @@ var "innerArg" $
              "darg" <<~ differentiateTerm @@ var "dx" @@ var "arg" $
              differentiateBinary @@ var "bfname"
                @@ var "innerArg"
                @@ var "arg"
                @@ var "dinner"
                @@ var "darg"],
        -- Lambda head: chain rule (\y -> body)(g)' = (\y -> d(body)/dy)(g) * g'
        _Term_lambda>>: constant $
          "dfunc" <<~ differentiateFunction @@ var "func" $
          Eithers.map
            ("darg" ~> DeepMath.mulFloat64
              (Core.termApplication $ Core.application (var "dfunc") (var "arg"))
              (var "darg"))
            (differentiateTerm @@ var "dx" @@ var "arg")],

    -- Function (lambda): d/dx(\y -> body) = \y -> d/dx(body)
    -- (The bound variable y is different from x, so we differentiate the body)
    _Term_lambda>>: "l" ~>
      Logic.ifElse (Equality.equal (Core.lambdaParameter $ var "l") (var "dx"))
        -- Lambda binds the differentiation variable: derivative is zero function
        (right $ DeepCore.lambdaTyped
          (Core.lambdaParameter $ var "l")
          (Core.lambdaDomain $ var "l")
          (f64 0.0))
        -- Lambda binds a different variable: differentiate the body
        (Eithers.map
          ("dbody" ~> DeepCore.lambdaTyped
            (Core.lambdaParameter $ var "l")
            (Core.lambdaDomain $ var "l")
            (var "dbody"))
          (differentiateTerm @@ var "dx" @@ Core.lambdaBody (var "l"))),
    _Term_cases>>: constant $ right $ f64 0.0,
    _Term_project>>: constant $ right $ f64 0.0,
    _Term_unwrap>>: constant $ right $ f64 0.0,

    -- Let: differentiate bindings and body
    _Term_let>>: "l" ~>
      "dbindings" <<~ Eithers.mapList
        ("b" ~> Eithers.map
          ("dterm" ~> Core.binding (Core.bindingName $ var "b") (var "dterm") nothing)
          (differentiateTerm @@ var "dx" @@ Core.bindingTerm (var "b")))
        (Core.letBindings $ var "l") $
      Eithers.map
        ("dbody" ~> Core.termLet $ Core.let_ (var "dbindings") (var "dbody"))
        (differentiateTerm @@ var "dx" @@ Core.letBody (var "l")),

    -- Annotated: strip annotation and differentiate
    _Term_annotated>>: "at" ~>
      differentiateTerm @@ var "dx" @@ Core.annotatedTermBody (var "at"),

    -- List: differentiate each element
    _Term_list>>: "elems" ~>
      Eithers.map
        ("delems" ~> Core.termList $ var "delems")
        (Eithers.mapList (differentiateTerm @@ var "dx") (var "elems")),

    -- Pair: differentiate both components
    _Term_pair>>: "p" ~>
      "dfirst" <<~ differentiateTerm @@ var "dx" @@ Pairs.first (var "p") $
      Eithers.map
        ("dsecond" ~> Core.termPair $ pair (var "dfirst") (var "dsecond"))
        (differentiateTerm @@ var "dx" @@ Pairs.second (var "p")),

    -- Record: differentiate each field
    _Term_record>>: "r" ~>
      Eithers.map
        ("dfields" ~> Core.termRecord $ Core.record (Core.recordTypeName $ var "r") (var "dfields"))
        (Eithers.mapList
          ("fld" ~> Eithers.map
            ("dterm" ~> Core.field (Core.fieldName $ var "fld") (var "dterm"))
            (differentiateTerm @@ var "dx" @@ Core.fieldTerm (var "fld")))
          (Core.recordFields $ var "r")),

    -- Type application / type lambda: strip and differentiate the body
    _Term_typeApplication>>: "ta" ~>
      differentiateTerm @@ var "dx" @@ Core.typeApplicationTermBody (var "ta"),
    _Term_typeLambda>>: "tl" ~>
      differentiateTerm @@ var "dx" @@ Core.typeLambdaBody (var "tl"),

    -- Constants and other value forms: derivative is zero
    _Term_unit>>: constant $ right $ f64 0.0,
    _Term_set>>: constant $ right $ f64 0.0,
    _Term_map>>: constant $ right $ f64 0.0,
    _Term_either>>: constant $ right $ f64 0.0,
    _Term_optional>>: constant $ right $ f64 0.0,
    _Term_inject>>: constant $ right $ f64 0.0,
    _Term_wrap>>: constant $ right $ f64 0.0]

-- Helper: construct a float64 literal term from a Haskell Double
f64 :: Double -> TypedTerm Term
f64 = MetaTerms.float64

-- | Compute the gradient of a term with respect to a list of named variables.
--   Returns a record term where each field is the partial derivative of the term
--   with respect to the corresponding variable.
gradient :: TypedTermDefinition (Name -> [Name] -> Term -> Prelude.Either Error Term)
gradient = define "gradient" $
  doc "Compute the gradient of a term as a record of partial derivatives" $
  "typeName" ~> "vars" ~> "term" ~>
  Eithers.map
    ("fields" ~> Core.termRecord $ Core.record (var "typeName") (var "fields"))
    (Eithers.mapList ("v" ~>
      Eithers.map
        ("dterm" ~> Core.field (var "v") (var "dterm"))
        (differentiateTerm @@ var "v" @@ var "term"))
      (var "vars"))

-- | Look up the derivative of a unary Float64 primitive by name.
--   Returns Just a term representing the derivative function (a lambda),
--   or Nothing if the primitive is not differentiable.
primitiveDerivative :: TypedTermDefinition (Name -> Maybe Term)
primitiveDerivative = define "primitiveDerivative" $
  doc "Look up the derivative of a unary Float64 primitive" $
  "name" ~>
  -- d/dx(sin(x)) = cos(x)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.sin)))
    (just $ DeepMath.ref DefMath.cos) $
  -- d/dx(cos(x)) = -sin(x)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.cos)))
    (just $ DeepCore.lambda "_x" (DeepMath.negateFloat64 (DeepMath.sin (DeepCore.var "_x")))) $
  -- d/dx(tan(x)) = 1/cos(x)^2
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.tan)))
    (just $ DeepCore.lambda "_x" (DeepMath.pow (DeepMath.cos (DeepCore.var "_x")) (f64 (-2.0)))) $
  -- d/dx(exp(x)) = exp(x)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.exp)))
    (just $ DeepMath.ref DefMath.exp) $
  -- d/dx(log(x)) = 1/x
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.log)))
    (just $ DeepCore.lambda "_x" (DeepMath.pow (DeepCore.var "_x") (f64 (-1.0)))) $
  -- d/dx(sqrt(x)) = 1/(2*sqrt(x))
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.sqrt)))
    (just $ DeepCore.lambda "_x" (DeepMath.mulFloat64 (f64 0.5)
        (DeepMath.pow (DeepMath.sqrt (DeepCore.var "_x")) (f64 (-1.0))))) $
  -- d/dx(asin(x)) = 1/sqrt(1 - x^2)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.asin)))
    (just $ DeepCore.lambda "_x" (DeepMath.pow
        (DeepMath.sqrt
          (DeepMath.subFloat64 (f64 1.0) (DeepMath.mulFloat64
            (DeepCore.var "_x")
            (DeepCore.var "_x"))))
        (f64 (-1.0)))) $
  -- d/dx(acos(x)) = -1/sqrt(1 - x^2)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.acos)))
    (just $ DeepCore.lambda "_x" (DeepMath.negateFloat64 $ DeepMath.pow
        (DeepMath.sqrt
          (DeepMath.subFloat64 (f64 1.0) (DeepMath.mulFloat64
            (DeepCore.var "_x")
            (DeepCore.var "_x"))))
        (f64 (-1.0)))) $
  -- d/dx(atan(x)) = 1/(1 + x^2)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.atan)))
    (just $ DeepCore.lambda "_x" (DeepMath.pow
        (DeepMath.addFloat64 (f64 1.0) (DeepMath.mulFloat64
          (DeepCore.var "_x")
          (DeepCore.var "_x")))
        (f64 (-1.0)))) $
  -- d/dx(sinh(x)) = cosh(x)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.sinh)))
    (just $ DeepMath.ref DefMath.cosh) $
  -- d/dx(cosh(x)) = sinh(x)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.cosh)))
    (just $ DeepMath.ref DefMath.sinh) $
  -- d/dx(tanh(x)) = 1 - tanh(x)^2
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.tanh)))
    (just $ DeepCore.lambda "_x" (DeepMath.subFloat64 (f64 1.0)
        (DeepMath.mulFloat64
          (DeepMath.tanh (DeepCore.var "_x"))
          (DeepMath.tanh (DeepCore.var "_x"))))) $
  -- d/dx(asinh(x)) = 1/sqrt(x^2 + 1)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.asinh)))
    (just $ DeepCore.lambda "_x" (DeepMath.pow
        (DeepMath.sqrt
          (DeepMath.addFloat64
            (DeepMath.mulFloat64
              (DeepCore.var "_x")
              (DeepCore.var "_x"))
            (f64 1.0)))
        (f64 (-1.0)))) $
  -- d/dx(acosh(x)) = 1/sqrt(x^2 - 1)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.acosh)))
    (just $ DeepCore.lambda "_x" (DeepMath.pow
        (DeepMath.sqrt
          (DeepMath.subFloat64
            (DeepMath.mulFloat64
              (DeepCore.var "_x")
              (DeepCore.var "_x"))
            (f64 1.0)))
        (f64 (-1.0)))) $
  -- d/dx(atanh(x)) = 1/(1 - x^2)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.atanh)))
    (just $ DeepCore.lambda "_x" (DeepMath.pow
        (DeepMath.subFloat64 (f64 1.0) (DeepMath.mulFloat64
          (DeepCore.var "_x")
          (DeepCore.var "_x")))
        (f64 (-1.0)))) $
  -- d/dx(negate(x)) = -1
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.negate)))
    (just $ DeepCore.lambda "_x" (f64 (-1.0))) $
  -- d/dx(abs(x)) = signum(x)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.abs)))
    (just $ DeepMath.ref DefMath.signum) $
  -- d/dx(ceiling(x)) = 0  (piecewise constant)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.ceiling)))
    (just $ DeepCore.lambda "_x" (f64 0.0)) $
  -- d/dx(floor(x)) = 0
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.floor)))
    (just $ DeepCore.lambda "_x" (f64 0.0)) $
  -- d/dx(round(x)) = 0
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.round)))
    (just $ DeepCore.lambda "_x" (f64 0.0)) $
  -- d/dx(truncate(x)) = 0
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.truncate)))
    (just $ DeepCore.lambda "_x" (f64 0.0)) $
  -- d/dx(signum(x)) = 0  (piecewise constant)
  Logic.ifElse (Equality.equal (var "name") (encodedName (Prims.primName DefMath.signum)))
    (just $ DeepCore.lambda "_x" (f64 0.0)) $
  -- Unknown primitive
  nothing
