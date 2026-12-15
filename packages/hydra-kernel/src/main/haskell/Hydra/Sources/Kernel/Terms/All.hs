-- | All of Hydra's term-level kernel modules
module Hydra.Sources.Kernel.Terms.All where

import Hydra.Kernel
import Hydra.Sources.Kernel.AlignDependencies (alignDependencies)

import qualified Hydra.Sources.Kernel.Terms.Adapt           as Adapt
import qualified Hydra.Sources.Kernel.Terms.Analysis        as Analysis
import qualified Hydra.Sources.Kernel.Terms.Annotations     as Annotations
import qualified Hydra.Sources.Kernel.Terms.Arity           as Arity
import qualified Hydra.Sources.Kernel.Terms.Bootstrap        as Bootstrap
import qualified Hydra.Sources.Kernel.Terms.Checking        as Checking
import qualified Hydra.Sources.Kernel.Terms.Classes         as Classes
import qualified Hydra.Sources.Kernel.Terms.Generation      as Generation
import qualified Hydra.Sources.Kernel.Terms.Testdoc         as Testdoc
import qualified Hydra.Sources.Kernel.Terms.Constants       as Constants
import qualified Hydra.Sources.Kernel.Terms.Decoding        as Decoding
import qualified Hydra.Sources.Kernel.Terms.Dependencies    as Dependencies
import qualified Hydra.Sources.Kernel.Terms.Differentiation as Differentiation
import qualified Hydra.Sources.Kernel.Terms.Dsls            as Dsls
import qualified Hydra.Sources.Kernel.Terms.Encoding        as Encoding
import qualified Hydra.Sources.Kernel.Terms.Environment     as Environment
import qualified Hydra.Sources.Kernel.Terms.Extract.Core    as ExtractCore
import qualified Hydra.Sources.Kernel.Terms.Extract.Util    as ExtractUtil
import qualified Hydra.Sources.Kernel.Terms.Formatting      as Formatting
import qualified Hydra.Sources.Kernel.Terms.Hoisting        as Hoisting
import qualified Hydra.Sources.Kernel.Terms.Inference       as Inference
import qualified Hydra.Sources.Kernel.Terms.Languages       as Languages
import qualified Hydra.Sources.Kernel.Terms.Lexical         as Lexical
import qualified Hydra.Sources.Kernel.Terms.Literals        as Literals

import qualified Hydra.Sources.Kernel.Lib.Chars             as LibChars
import qualified Hydra.Sources.Kernel.Lib.Defaults          as LibDefaults
import qualified Hydra.Sources.Kernel.Lib.Effects           as LibEffects
import qualified Hydra.Sources.Kernel.Lib.Eithers           as LibEithers
import qualified Hydra.Sources.Kernel.Lib.Equality          as LibEquality
import qualified Hydra.Sources.Kernel.Lib.Files             as LibFiles
import qualified Hydra.Sources.Kernel.Lib.Functions         as LibFunctions
import qualified Hydra.Sources.Kernel.Lib.Hashing           as LibHashing
import qualified Hydra.Sources.Kernel.Lib.Lists              as LibLists
import qualified Hydra.Sources.Kernel.Lib.Literals          as LibLiterals
import qualified Hydra.Sources.Kernel.Lib.Logic             as LibLogic
import qualified Hydra.Sources.Kernel.Lib.Maps              as LibMaps
import qualified Hydra.Sources.Kernel.Lib.Math              as LibMath
import qualified Hydra.Sources.Kernel.Lib.Optionals            as LibOptionals
import qualified Hydra.Sources.Kernel.Lib.Ordering          as LibOrdering
import qualified Hydra.Sources.Kernel.Lib.Pairs             as LibPairs
import qualified Hydra.Sources.Kernel.Lib.Regex             as LibRegex
import qualified Hydra.Sources.Kernel.Lib.Sets              as LibSets
import qualified Hydra.Sources.Kernel.Lib.Strings           as LibStrings
import qualified Hydra.Sources.Kernel.Lib.System            as LibSystem
import qualified Hydra.Sources.Kernel.Lib.Text              as LibText
import qualified Hydra.Sources.Kernel.Terms.Matching        as Matching
import qualified Hydra.Sources.Kernel.Terms.Names           as Names
import qualified Hydra.Sources.Kernel.Terms.Ordering        as Ordering
import qualified Hydra.Sources.Kernel.Terms.Parsers         as Parsers
import qualified Hydra.Sources.Kernel.Terms.Positions       as Positions
import qualified Hydra.Sources.Kernel.Terms.Predicates     as Predicates
import qualified Hydra.Sources.Kernel.Terms.Reduction       as Reduction
import qualified Hydra.Sources.Kernel.Terms.Reflect         as Reflect
import qualified Hydra.Sources.Kernel.Terms.Refs            as Refs
import qualified Hydra.Sources.Kernel.Terms.Resolution     as Resolution
import qualified Hydra.Sources.Kernel.Terms.Rewriting       as Rewriting
import qualified Hydra.Sources.Kernel.Terms.Scoping         as Scoping
import qualified Hydra.Sources.Kernel.Terms.Serialization   as Serialization
import qualified Hydra.Sources.Kernel.Terms.Strip           as Strip
import qualified Hydra.Sources.Kernel.Terms.Subterms        as Subterms
import qualified Hydra.Sources.Kernel.Terms.Parse.Core        as ParseCore
import qualified Hydra.Sources.Kernel.Terms.Parse.Docs        as ParseDocs
import qualified Hydra.Sources.Kernel.Terms.Parse.Packaging   as ParsePackaging
import qualified Hydra.Sources.Kernel.Terms.Print.Docs        as PrintDocs
import qualified Hydra.Sources.Kernel.Terms.Print.Markdown    as PrintMarkdown
import qualified Hydra.Sources.Kernel.Terms.Print.Packaging  as PrintPackaging
import qualified Hydra.Sources.Kernel.Terms.Print.Paths      as PrintPaths
import qualified Hydra.Sources.Kernel.Terms.Print.Core       as PrintCore
import qualified Hydra.Sources.Kernel.Terms.Print.Errors      as PrintError
import qualified Hydra.Sources.Kernel.Terms.Print.Error.Core as PrintErrorCore
import qualified Hydra.Sources.Kernel.Terms.Print.Error.Packaging as PrintErrorPackaging
import qualified Hydra.Sources.Kernel.Terms.Print.Graph      as PrintGraph
import qualified Hydra.Sources.Kernel.Terms.Print.Variants       as PrintVariants
import qualified Hydra.Sources.Kernel.Terms.Print.Typing     as PrintTyping
import qualified Hydra.Sources.Kernel.Terms.Print.Util       as PrintUtil
import qualified Hydra.Sources.Kernel.Terms.Parse.Regex      as ParseRegex
import qualified Hydra.Sources.Kernel.Terms.Print.Emacs.Regex as PrintEmacsRegex
import qualified Hydra.Sources.Kernel.Terms.Print.Pcre.Regex  as PrintPcreRegex
import qualified Hydra.Sources.Kernel.Terms.Print.Posix.Regex as PrintPosixRegex
import qualified Hydra.Sources.Kernel.Terms.Print.Regex      as PrintRegex
import qualified Hydra.Sources.Kernel.Terms.Sorting         as Sorting
import qualified Hydra.Sources.Kernel.Terms.Substitution    as Substitution
import qualified Hydra.Sources.Kernel.Terms.Templates       as Templates
import qualified Hydra.Sources.Kernel.Terms.Unification     as Unification
import qualified Hydra.Sources.Kernel.Terms.Validate.Core  as ValidateCore
import qualified Hydra.Sources.Kernel.Terms.Variables       as Variables
import qualified Hydra.Sources.Kernel.Terms.Validate.Packaging as ValidatePackaging
import qualified Hydra.Sources.Kernel.Terms.Validate.Paths  as ValidatePaths
import qualified Hydra.Sources.Kernel.Terms.Validate.Totality as ValidateTotality


kernelTermsModules :: [Module]
kernelTermsModules = fmap alignDependencies kernelPrimaryTermsModules

kernelPrimaryTermsModules :: [Module]
kernelPrimaryTermsModules = [
  Adapt.module_,
  Analysis.module_,
  Annotations.module_,
  Arity.module_,
  Bootstrap.module_,
  Checking.module_,
  Classes.module_,
  Generation.module_,
  Testdoc.module_,
  Constants.module_,
  Decoding.module_,
  Dependencies.module_,
  Differentiation.module_,
  Dsls.module_,
  Encoding.module_,
  Environment.module_,
  ExtractCore.module_,
  ExtractUtil.module_,
  Formatting.module_,
  Hoisting.module_,
  Inference.module_,
  Languages.module_,
  Lexical.module_,
  LibChars.module_,
  LibDefaults.module_,
  LibEffects.module_,
  LibEithers.module_,
  LibEquality.module_,
  LibFiles.module_,
  LibFunctions.module_,
  LibHashing.module_,
  LibLists.module_,
  LibLiterals.module_,
  LibLogic.module_,
  LibMaps.module_,
  LibMath.module_,
  LibOptionals.module_,
  LibOrdering.module_,
  LibPairs.module_,
  LibRegex.module_,
  LibSets.module_,
  LibStrings.module_,
  LibSystem.module_,
  LibText.module_,
  Literals.module_,

  Matching.module_,
  Names.module_,
  Ordering.module_,
  Parsers.module_,
  Positions.module_,
  Predicates.module_,
  Reduction.module_,
  Reflect.module_,
  Refs.module_,
  Resolution.module_,
  Rewriting.module_,
  Scoping.module_,
  Serialization.module_,
  Strip.module_,
  Subterms.module_,
  ParseCore.module_,
  ParseDocs.module_,
  ParsePackaging.module_,
  PrintDocs.module_,
  PrintMarkdown.module_,
  PrintPackaging.module_,
  PrintPaths.module_,
  PrintCore.module_,
  PrintError.module_,
  PrintErrorCore.module_,
  PrintErrorPackaging.module_,
  PrintGraph.module_,
  PrintVariants.module_,
  PrintTyping.module_,
  PrintUtil.module_,
  ParseRegex.module_,
  PrintEmacsRegex.module_,
  PrintPcreRegex.module_,
  PrintPosixRegex.module_,
  PrintRegex.module_,
  Sorting.module_,
  Substitution.module_,
  Templates.module_,
  Unification.module_,
  ValidateCore.module_,
  ValidatePackaging.module_,
  ValidatePaths.module_,
  ValidateTotality.module_,
  Variables.module_]

-- | The primitive-defining hydra.lib.* modules (a subset of kernelTermsModules).
-- These carry PrimitiveDefinitions only; they are the input to the term/primitive
-- DSL ref path (#467), which projects each primitive to a hydra.core.dsl.lib.<x> wrapper.
-- Deliberately NOT aligned (#837): aligned Lib dependencies are mutually cyclic (Sets <-> Lists default
-- implementations), and the generated hydra.core.dsl.lib.* wrappers import their dependencies' wrappers.
kernelLibModules :: [Module]
kernelLibModules = [
  LibChars.module_,
  LibDefaults.module_,
  LibEffects.module_,
  LibEithers.module_,
  LibEquality.module_,
  LibFiles.module_,
  LibFunctions.module_,
  LibLists.module_,
  LibLiterals.module_,
  LibLogic.module_,
  LibMaps.module_,
  LibMath.module_,
  LibOptionals.module_,
  LibOrdering.module_,
  LibPairs.module_,
  LibRegex.module_,
  LibSets.module_,
  LibStrings.module_,
  LibSystem.module_,
  LibText.module_]
