-- | Regression test for #740's encoder counterpart: encoder emission for a record field
-- whose type is a type application whose own argument is itself a type application
-- (e.g. @Box (Box string)@) produced an untyped (domain = Nothing) lambda when
-- eta-expanded for a target language without 'partialApplication' (e.g. Java), causing
-- Java/Scala coder emission to fail with an UntypedLambda checking error.
--
-- Root cause: 'Hydra.Sources.Kernel.Terms.Encoding'.encodeType/encodeTypeNamed's
-- _Type_application arm emitted a bare recursive encoder reference to the (polymorphic,
-- Forall-typed) encoder for the applied type, instead of an explicit TypeApplication --
-- the exact mirror of #740's original decoder-side bug. Since derived encode/decode
-- modules are written without inference (#476), nothing re-annotates the bare reference
-- later, so the untyped lambda survives to Java emission.
--
-- Fix: wrap the recursive encoder reference in an explicit TypeApplication carrying
-- 'encoderFullResultType' of the applied argument, matching decodeType's #740 fix exactly.
--
-- Placed Haskell-side (not as a translingual kernel Test/... DSL module), for the same
-- reason as #740's decoder-side spec (RecursiveParametricUnionDecoderSpec.hs): the defect
-- is not visible at the Term/JSON level -- the untyped lambdas are introduced by
-- Codegen.generateSourceFiles's internal eta-expansion pass (Reduction.etaExpandTerm),
-- Haskell host machinery with no DSL-level lever to invoke or observe.

module Hydra.NestedTypeApplicationEncoderSpec where

import Hydra.Kernel
import qualified Hydra.Core.Codegen as Codegen
import qualified Hydra.Generation as Generation
import qualified Hydra.Core.Languages as Languages
import qualified Hydra.Sources.Kernel.Manifest as KernelManifest
import qualified Hydra.Sources.Kernel.Terms.Encoding as Encoding
import qualified Hydra.Sources.Test.TestTypes as TestTypes
import qualified Hydra.Core.Overlay.Haskell.Dsl.Phantoms as Phantoms
import qualified Hydra.Core.Overlay.Haskell.Bootstrap as Bootstrap
import Hydra.Core.Typed (TypedTermDefinition(..), TypedTerm(..))

import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Maybe as Y
import qualified Data.Set as S
import qualified Test.Hspec as H
import qualified Test.HUnit.Lang as HL


-- | A Language matching Java's actual supportedFeatures ({nestedCaseStatements} only),
-- mirroring RecursiveParametricUnionDecoderSpec.hs's javaLikeLanguage. This is precisely
-- the setting that makes doExpand = True (eta-expansion enabled), the path where both
-- #740's decoder bug and this encoder counterpart live.
javaLikeLanguage :: Language
javaLikeLanguage = Languages.hydraLanguage {
  languageSupportedFeatures = S.fromList [LanguageFeatureNestedCaseStatements] }

-- | A standalone module containing the nested-type-application test fixtures (Box and
-- the record using Box (Box string)).
fixtureModule :: Module
fixtureModule = Module {
  moduleName = ModuleName "hydra.core.test.nestedTypeApplicationEncoderFixture",
  moduleDefinitions = [
    Phantoms.toDefinition TestTypes.testTypeBox,
    Phantoms.toDefinition TestTypes.testTypeNestedTypeApplication],
  moduleDependencies = [],
  moduleMetadata = Bootstrap.descriptionMetadata (Just "#740 encoder-counterpart regression fixture module")}

-- | The full kernel universe, needed for encoder synthesis and hoisting/eta-expansion to
-- resolve cross-references.
kernelUniverse :: [Module]
kernelUniverse = KernelManifest.mainModules

-- | Find every untyped (domain = Nothing) lambda parameter name in a term, with its path
-- (for diagnostics). Mirrors the walker in RecursiveParametricUnionDecoderSpec.hs.
untypedLambdaParams :: Term -> [(String, Name)]
untypedLambdaParams = go "root"
  where
    go path t = case t of
      TermAnnotated (AnnotatedTerm body _) -> go (path ++ ".annotated") body
      TermApplication (Application f a) -> go (path ++ ".app.fun") f ++ go (path ++ ".app.arg") a
      TermCases (CaseStatement _ mdflt cases) ->
        maybe [] (go (path ++ ".cases.default")) mdflt
          ++ L.concatMap (\(CaseAlternative n h) -> go (path ++ ".cases[" ++ unName n ++ "]") h) cases
      TermEither (Left l) -> go (path ++ ".either.left") l
      TermEither (Right r) -> go (path ++ ".either.right") r
      TermInject (Injection _ (Field _ ft)) -> go (path ++ ".inject") ft
      TermLambda (Lambda p mdom body) ->
        (if Y.isNothing mdom then [(path, p)] else [])
          ++ go (path ++ ".lambda[" ++ unName p ++ "]") body
      TermLet (Let bindings body) ->
        L.concatMap (\(Binding _ bt _) -> go (path ++ ".let") bt) bindings ++ go (path ++ ".let.body") body
      TermList xs -> L.concatMap (go (path ++ ".list[]")) xs
      TermOptional (Just x) -> go (path ++ ".optional") x
      TermPair (a, b) -> go (path ++ ".pair.first") a ++ go (path ++ ".pair.second") b
      TermTypeApplication (TypeApplicationTerm body _) -> go (path ++ ".tyapp") body
      TermTypeLambda (TypeLambda _ body) -> go (path ++ ".tylambda") body
      TermWrap (WrappedTerm _ body) -> go (path ++ ".wrap") body
      _ -> []

spec :: H.Spec
spec = H.describe "Encoder emission for a nested type application (#740 encoder counterpart)" $ do
  encoderModulesResult <- H.runIO $ return $
    Generation.generateEncoderModulesPure kernelUniverse [fixtureModule]

  H.it "encoder synthesis succeeds" $
    case encoderModulesResult of
      Left err -> HL.assertFailure err
      Right _ -> return ()

  case encoderModulesResult of
    Left _ -> return ()  -- already failed above; skip the rest
    Right encoderModules -> do
      let cx = emptyInferenceContext
          fullUniverse = kernelUniverse ++ [fixtureModule] ++ encoderModules
          -- Collect every untyped lambda found across all generated definitions for the
          -- encoder module(s); see RecursiveParametricUnionDecoderSpec.hs's collectUntyped
          -- for the required (Map filePath fileContent) return shape.
          collectUntyped :: Module -> [Definition] -> InferenceContext -> Graph -> Either Error (M.Map String String)
          collectUntyped mod' defs _cx2 _g =
            let allUntyped = L.concat [ untypedLambdaParams (termDefinitionBody td) | DefinitionTerm td <- defs ]
            in Right $ M.singleton (unModuleName (moduleName mod')) (show allUntyped)

      genResult <- H.runIO $ return $
        Codegen.generateSourceFiles collectUntyped javaLikeLanguage False Bootstrap.bootstrapGraph fullUniverse encoderModules cx

      H.it "Java-target emission succeeds with no untyped lambda" $
        case genResult of
          Left err -> HL.assertFailure (Generation.showError err)
          Right results -> do
            let allUntypedDumps = [ v | (_k, v) <- results, v /= show ([] :: [(String, Name)]) ]
            if L.null allUntypedDumps
              then return ()
              else HL.assertFailure $
                "Found untyped lambda(s): " ++ show allUntypedDumps

  -- Guard against the raw-vs-encoderFullResultType trap, mirroring the decoder spec's
  -- analogous check: the fix must thread the ENCODED result type through the recursive
  -- encoder's TypeApplication, not the raw applied type.
  H.it "nested _Type_application arm instantiates via encoderFullResultType, not the raw type (encodeType)" $ do
    let TypedTerm encodeTypeBody = typedTermDefinitionTerm Encoding.encodeType
    case findApplicationCaseHandler encodeTypeBody of
      Nothing -> HL.assertFailure "Could not find encodeType's _Type_application case alternative"
      Just handler ->
        if usesEncoderFullResultType handler
          then return ()
          else HL.assertFailure
            "encodeType's _Type_application arm does not reference encoderFullResultType \
            \-- likely regressed to the raw applied type (the green-but-wrong trap)"

  H.it "nested _Type_application arm instantiates via encoderFullResultType, not the raw type (encodeTypeNamed)" $ do
    let TypedTerm encodeTypeNamedBody = typedTermDefinitionTerm Encoding.encodeTypeNamed
    case findApplicationCaseHandler encodeTypeNamedBody of
      Nothing -> HL.assertFailure "Could not find encodeTypeNamed's _Type_application case alternative"
      Just handler ->
        if usesEncoderFullResultType handler
          then return ()
          else HL.assertFailure
            "encodeTypeNamed's _Type_application arm does not reference encoderFullResultType \
            \-- likely regressed to the raw applied type (the green-but-wrong trap)"

-- | Find the case-alternative handler tagged "application" within a hydra.core.model.Type
-- CaseStatement anywhere in the term (encodeType's/encodeTypeNamed's top-level match-on-Type).
findApplicationCaseHandler :: Term -> Maybe Term
findApplicationCaseHandler t = case t of
  TermAnnotated (AnnotatedTerm body _) -> findApplicationCaseHandler body
  TermLambda (Lambda _ _ body) -> findApplicationCaseHandler body
  TermApplication (Application f a) ->
    firstJust [findApplicationCaseHandler f, findApplicationCaseHandler a]
  TermCases (CaseStatement (Name "hydra.core.model.Type") _ cases) ->
    firstJust [Just h | CaseAlternative n h <- cases, unName n == "application"]
  _ -> Nothing
  where
    firstJust [] = Nothing
    firstJust (Just x : _) = Just x
    firstJust (Nothing : rest) = firstJust rest

-- | Does this term reference hydra.core.encoding.encoderFullResultType anywhere?
usesEncoderFullResultType :: Term -> Bool
usesEncoderFullResultType t = case t of
  TermVariable n -> unName n == "hydra.core.encoding.encoderFullResultType"
  TermAnnotated (AnnotatedTerm body _) -> usesEncoderFullResultType body
  TermApplication (Application f a) -> usesEncoderFullResultType f || usesEncoderFullResultType a
  TermInject (Injection _ (Field _ ft)) -> usesEncoderFullResultType ft
  TermLambda (Lambda _ _ body) -> usesEncoderFullResultType body
  TermLet (Let bindings body) ->
    any (\(Binding _ bt _) -> usesEncoderFullResultType bt) bindings || usesEncoderFullResultType body
  TermList xs -> any usesEncoderFullResultType xs
  TermPair (a, b) -> usesEncoderFullResultType a || usesEncoderFullResultType b
  TermRecord (Record _ fields) -> any (\(Field _ ft) -> usesEncoderFullResultType ft) fields
  TermTypeApplication (TypeApplicationTerm body _) -> usesEncoderFullResultType body
  TermWrap (WrappedTerm _ body) -> usesEncoderFullResultType body
  _ -> False
