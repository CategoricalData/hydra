module Hydra.Sources.Haskell.Operators where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel hiding (orOp)
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Annotations                     as Annotations
import qualified Hydra.Core.Overlay.Haskell.Bootstrap                       as Bootstrap
import qualified Hydra.Core.Overlay.Haskell.Dsl.LiteralTypes                    as LiteralTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Literals                        as Literals
import qualified Hydra.Core.Dsl.Paths                  as Paths
import qualified Hydra.Core.Dsl.Ast                        as Ast
import qualified Hydra.Core.Overlay.Haskell.Dsl.Base                       as MetaBase
import qualified Hydra.Core.Dsl.Coders                     as Coders
import qualified Hydra.Core.Dsl.Util                    as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Core                       as Core
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Graph                      as Graph
import qualified Hydra.Core.Dsl.Json.Model                       as Json
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Eithers                as Eithers
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Math                   as Math
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Dsl.Lib.Sets                   as Sets
import qualified Hydra.Core.Dsl.Packaging                     as Packaging
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Terms                      as MetaTerms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Testing                    as Testing
import qualified Hydra.Core.Dsl.Topology                   as Topology
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Types                      as MetaTypes
import qualified Hydra.Core.Dsl.Typing                     as Typing
import qualified Hydra.Core.Dsl.Util                       as Util
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Variants                   as Variants
import qualified Hydra.Core.Overlay.Haskell.Dsl.Prims                           as Prims
import qualified Hydra.Core.Overlay.Haskell.Dsl.Meta.Tabular                         as Tabular
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms                           as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Tests                           as Tests
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                           as Types
import qualified Hydra.Sources.Kernel.Terms.Adapt           as Adapt
import qualified Hydra.Sources.Kernel.Terms.All            as KernelTerms
import qualified Hydra.Sources.Kernel.Terms.Annotations    as Annotations
import qualified Hydra.Sources.Kernel.Terms.Arity          as Arity
import qualified Hydra.Sources.Kernel.Terms.Checking       as Checking
import qualified Hydra.Sources.Kernel.Terms.Constants      as Constants
import qualified Hydra.Sources.Kernel.Terms.Extract.Core   as ExtractCore
import qualified Hydra.Sources.Kernel.Terms.Extract.Util   as ExtractUtil
import qualified Hydra.Sources.Kernel.Terms.Formatting     as Formatting
import qualified Hydra.Sources.Kernel.Terms.Inference      as Inference
import qualified Hydra.Sources.Kernel.Terms.Languages      as Languages
import qualified Hydra.Sources.Kernel.Terms.Lexical        as Lexical
import qualified Hydra.Sources.Kernel.Terms.Literals       as Literals
import qualified Hydra.Sources.Kernel.Terms.Names          as Names
import qualified Hydra.Sources.Kernel.Terms.Reduction      as Reduction
import qualified Hydra.Sources.Kernel.Terms.Reflect        as Reflect
import qualified Hydra.Sources.Kernel.Terms.Rewriting      as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Serialization  as Serialization
import qualified Hydra.Sources.Kernel.Terms.Print.Paths as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core      as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Graph     as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants      as PrintVariants
import qualified Hydra.Sources.Kernel.Terms.Print.Typing    as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Sorting        as Sorting
import qualified Hydra.Sources.Kernel.Terms.Substitution   as Substitution
import qualified Hydra.Sources.Kernel.Terms.Templates      as Templates
import qualified Hydra.Sources.Kernel.Terms.Unification    as Unification
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))
import qualified Data.Int                                  as I
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S
import qualified Data.Maybe                                as Y

-- Additional imports
import Hydra.Core.Ast


ns :: ModuleName
ns = ModuleName "hydra.haskell.operators"

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = Bootstrap.unqualifiedDep <$> [ModuleName "hydra.core.ast", ModuleName "hydra.core.lib.math", ModuleName "hydra.core.serialization"],
            moduleMetadata = Bootstrap.descriptionMetadata (Just "AST operators for Haskell")}
  where
    definitions = [
      toDefinition andOp,
      toDefinition apOp,
      toDefinition appOp,
      toDefinition applyOp,
      toDefinition arrowOp,
      toDefinition assertOp,
      toDefinition bindOp,
      toDefinition caseOp,
      toDefinition composeOp,
      toDefinition concatOp,
      toDefinition consOp,
      toDefinition defineOp,
      toDefinition diamondOp,
      toDefinition divOp,
      toDefinition divideOp,
      toDefinition elemOp,
      toDefinition equalOp,
      toDefinition fmapOp,
      toDefinition gtOp,
      toDefinition gteOp,
      toDefinition indexOp,
      toDefinition lambdaOp,
      toDefinition ltOp,
      toDefinition lteOp,
      toDefinition minusOp,
      toDefinition modOp,
      toDefinition multOp,
      toDefinition neqOp,
      toDefinition notElemOp,
      toDefinition orOp,
      toDefinition plusOp,
      toDefinition quotOp,
      toDefinition remOp,
      toDefinition typeOp]

andOp :: TypedTermDefinition Op
andOp = haskellOperatorsDefinition "andOp" $
  doc "Logical AND operator (&&)" $
  Serialization.op @@ string "&&" @@ int32 3 @@ Ast.associativityRight

apOp :: TypedTermDefinition Op
apOp = haskellOperatorsDefinition "apOp" $
  doc "Applicative apply operator (<*>)" $
  Serialization.op @@ string "<*>" @@ int32 4 @@ Ast.associativityLeft

appOp :: TypedTermDefinition Op
appOp = haskellOperatorsDefinition "appOp" $
  doc "Function application operator (whitespace)" $
  Ast.op
    (Ast.symbol $ string "")
    (Ast.padding Ast.wsNone Ast.wsSpace)
    (Ast.precedence $ int32 0)
    Ast.associativityLeft

applyOp :: TypedTermDefinition Op
applyOp = haskellOperatorsDefinition "applyOp" $
  doc "Low-precedence function application ($)" $
  Serialization.op @@ string "$" @@ int32 0 @@ Ast.associativityRight

arrowOp :: TypedTermDefinition Op
arrowOp = haskellOperatorsDefinition "arrowOp" $
  doc "Function type arrow (->)" $
  Serialization.op @@ string "->" @@ (Math.negate $ int32 1) @@ Ast.associativityRight

assertOp :: TypedTermDefinition Op
assertOp = haskellOperatorsDefinition "assertOp" $
  doc "Type class constraint arrow (=>)" $
  Serialization.op @@ string "=>" @@ int32 0 @@ Ast.associativityNone

bindOp :: TypedTermDefinition Op
bindOp = haskellOperatorsDefinition "bindOp" $
  doc "Monadic bind operator (>>=)" $
  Serialization.op @@ string ">>=" @@ int32 1 @@ Ast.associativityLeft

caseOp :: TypedTermDefinition Op
caseOp = haskellOperatorsDefinition "caseOp" $
  doc "Case alternative arrow (->)" $
  Serialization.op @@ string "->" @@ int32 0 @@ Ast.associativityNone

composeOp :: TypedTermDefinition Op
composeOp = haskellOperatorsDefinition "composeOp" $
  doc "Function composition (.)" $
  Serialization.op @@ string "." @@ int32 9 @@ Ast.associativityLeft

concatOp :: TypedTermDefinition Op
concatOp = haskellOperatorsDefinition "concatOp" $
  doc "List concatenation (++)" $
  Serialization.op @@ string "++" @@ int32 5 @@ Ast.associativityRight

consOp :: TypedTermDefinition Op
consOp = haskellOperatorsDefinition "consOp" $
  doc "List cons (:)" $
  Serialization.op @@ string ":" @@ int32 5 @@ Ast.associativityRight

defineOp :: TypedTermDefinition Op
defineOp = haskellOperatorsDefinition "defineOp" $
  doc "Definition operator (=)" $
  Serialization.op @@ string "=" @@ int32 0 @@ Ast.associativityNone

diamondOp :: TypedTermDefinition Op
diamondOp = haskellOperatorsDefinition "diamondOp" $
  doc "Semigroup append (<>)" $
  Serialization.op @@ string "<>" @@ int32 6 @@ Ast.associativityRight

divOp :: TypedTermDefinition Op
divOp = haskellOperatorsDefinition "divOp" $
  doc "Integer division (`div`)" $
  Serialization.op @@ string "`div`" @@ int32 7 @@ Ast.associativityLeft

divideOp :: TypedTermDefinition Op
divideOp = haskellOperatorsDefinition "divideOp" $
  doc "Fractional division (/)" $
  Serialization.op @@ string "/" @@ int32 7 @@ Ast.associativityLeft

elemOp :: TypedTermDefinition Op
elemOp = haskellOperatorsDefinition "elemOp" $
  doc "List membership (`elem`)" $
  Serialization.op @@ string "`elem`" @@ int32 4 @@ Ast.associativityNone

equalOp :: TypedTermDefinition Op
equalOp = haskellOperatorsDefinition "equalOp" $
  doc "Equality comparison (==)" $
  Serialization.op @@ string "==" @@ int32 4 @@ Ast.associativityNone

fmapOp :: TypedTermDefinition Op
fmapOp = haskellOperatorsDefinition "fmapOp" $
  doc "Functor map (<$>)" $
  Serialization.op @@ string "<$>" @@ int32 4 @@ Ast.associativityLeft

gtOp :: TypedTermDefinition Op
gtOp = haskellOperatorsDefinition "gtOp" $
  doc "Greater than (>)" $
  Serialization.op @@ string ">" @@ int32 4 @@ Ast.associativityNone

gteOp :: TypedTermDefinition Op
gteOp = haskellOperatorsDefinition "gteOp" $
  doc "Greater than or equal (>=)" $
  Serialization.op @@ string ">=" @@ int32 4 @@ Ast.associativityNone

haskellOperatorsDefinition :: String -> TypedTerm a -> TypedTermDefinition a
haskellOperatorsDefinition = definitionInModule module_

indexOp :: TypedTermDefinition Op
indexOp = haskellOperatorsDefinition "indexOp" $
  doc "List indexing (!!)" $
  Serialization.op @@ string "!!" @@ int32 9 @@ Ast.associativityLeft

lambdaOp :: TypedTermDefinition Op
lambdaOp = haskellOperatorsDefinition "lambdaOp" $
  doc "Lambda body arrow (->)" $
  Serialization.op @@ string "->" @@ (Math.negate $ int32 1) @@ Ast.associativityRight

ltOp :: TypedTermDefinition Op
ltOp = haskellOperatorsDefinition "ltOp" $
  doc "Less than (<)" $
  Serialization.op @@ string "<" @@ int32 4 @@ Ast.associativityNone

lteOp :: TypedTermDefinition Op
lteOp = haskellOperatorsDefinition "lteOp" $
  doc "Less than or equal (<=)" $
  Serialization.op @@ string ">=" @@ int32 4 @@ Ast.associativityNone

minusOp :: TypedTermDefinition Op
minusOp = haskellOperatorsDefinition "minusOp" $
  doc "Subtraction (-). Originally: associativityLeft" $
  Serialization.op @@ string "-" @@ int32 6 @@ Ast.associativityBoth

modOp :: TypedTermDefinition Op
modOp = haskellOperatorsDefinition "modOp" $
  doc "Modulo (`mod`)" $
  Serialization.op @@ string "`mod`" @@ int32 7 @@ Ast.associativityLeft

multOp :: TypedTermDefinition Op
multOp = haskellOperatorsDefinition "multOp" $
  doc "Multiplication (*). Originally: associativityLeft" $
  Serialization.op @@ string "*" @@ int32 7 @@ Ast.associativityBoth

neqOp :: TypedTermDefinition Op
neqOp = haskellOperatorsDefinition "neqOp" $
  doc "Not equal (/=)" $
  Serialization.op @@ string "/=" @@ int32 4 @@ Ast.associativityNone

notElemOp :: TypedTermDefinition Op
notElemOp = haskellOperatorsDefinition "notElemOp" $
  doc "List non-membership (`notElem`)" $
  Serialization.op @@ string "`notElem`" @@ int32 4 @@ Ast.associativityNone

orOp :: TypedTermDefinition Op
orOp = haskellOperatorsDefinition "orOp" $
  doc "Logical OR (||)" $
  Serialization.op @@ string "||" @@ int32 2 @@ Ast.associativityRight

plusOp :: TypedTermDefinition Op
plusOp = haskellOperatorsDefinition "plusOp" $
  doc "Addition (+). Originally: associativityLeft" $
  Serialization.op @@ string "+" @@ int32 6 @@ Ast.associativityBoth

quotOp :: TypedTermDefinition Op
quotOp = haskellOperatorsDefinition "quotOp" $
  doc "Integer quotient (`quot`)" $
  Serialization.op @@ string "`quot`" @@ int32 7 @@ Ast.associativityLeft

remOp :: TypedTermDefinition Op
remOp = haskellOperatorsDefinition "remOp" $
  doc "Integer remainder (`rem`)" $
  Serialization.op @@ string "`rem`" @@ int32 7 @@ Ast.associativityLeft

typeOp :: TypedTermDefinition Op
typeOp = haskellOperatorsDefinition "typeOp" $
  doc "Type annotation (::)" $
  Serialization.op @@ string "::" @@ int32 0 @@ Ast.associativityNone
