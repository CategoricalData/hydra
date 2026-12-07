{-
stack ghci hydra:lib hydra:hydra-test

Test.Hspec.hspec Hydra.ShaclCoderSpec.spec
-}

module Hydra.ShaclCoderSpec where

import Hydra.Kernel
import Hydra.Core.Overlay.Haskell.Dsl.Terms as Terms
import qualified Hydra.Rdf.Shacl.Coder as ShaclCoder
import qualified Hydra.Rdf.Shacl.Model as ShaclModel
import qualified Hydra.Rdf.ShaclRdf as ShaclRdf
import qualified Hydra.Rdf.Syntax as Rdf

import Hydra.TestUtils

import qualified Data.Char as C
import qualified Data.Maybe as Y
import qualified Data.Set as S
import qualified Test.Hspec as H


-- | Regression test for #653: encodeTerm had no case for Term.Unit, so any injection whose field is
-- unit-valued (i.e. an enum instance, via injectUnit) failed with "unsupported term variant" instead
-- of encoding. See packages/hydra-rdf/src/main/haskell/Hydra/Sources/Shacl/Coder.hs, encodeTerm.
spec :: H.Spec
spec = do
 H.describe "Shacl.Coder.encodeTerm" $ do

  -- #879: a unit value is a typed node (never zero triples), so the property carrying it is present
  H.it "encodes a bare Term.Unit as one typed description (#879)" $ do
    case mapError $ ShaclCoder.encodeTerm testSubject Terms.unit 0 testGraph of
      Left e -> H.expectationFailure $ "encodeTerm failed: " ++ e
      Right (descs, cx) -> do
        cx `H.shouldBe` 0
        length descs `H.shouldBe` 1
        S.size (Rdf.unGraph $ Rdf.descriptionGraph $ head descs) `H.shouldBe` 1

  H.it "gives a unit-valued field a triple, so the union branch's property is present (#879)" $ do
    case mapError $ ShaclCoder.encodeTerm testSubject enumInstance 0 testGraph of
      Left e -> H.expectationFailure $ "encodeTerm failed: " ++ e
      Right (descs, _) -> do
        let triples = S.toList $ Rdf.unGraph $ Rdf.descriptionGraph $ head descs
        -- rdf:type for the union, the field's property triple, and rdf:type for the unit node
        length triples `H.shouldBe` 3

  H.it "encodes an injection with a unit-valued field (the enum-instance idiom)" $ do
    shouldSucceed
      (mapError $ ShaclCoder.encodeTerm testSubject enumInstance 0 testGraph)

  -- Regression tests for #654 Bug A: encodeTerm's _Term_wrap case used to call withType
  -- directly on the wrapped body's Description, whose subject can be a literal (RDF forbids
  -- literal-subject triples) -- crashing on any wrapped literal. Fixed by normalizing the
  -- wrapped term to a single-field record (wrapTermToRecord) before encoding, so the subject
  -- is always the caller's own IRI/bnode, never a literal.
  H.describe "Shacl.Coder.encodeTerm on Term.Wrap (#654 Bug A)" $ do

    H.it "encodes a wrapped string literal without crashing, tagging the wrapper type" $ do
      let wrapped = TermWrap (WrappedTerm (Name "test.MyId") (Terms.string "hello"))
      case mapError $ ShaclCoder.encodeTerm testSubject wrapped 0 testGraph of
        Left e -> H.expectationFailure $ "encodeTerm failed: " ++ e
        Right (descs, _) -> do
          length descs `H.shouldBe` 1
          let triples = S.toList $ Rdf.unGraph $ Rdf.descriptionGraph $ head descs
          -- one triple for rdf:type (the wrapper name), one for the "value" field
          length triples `H.shouldBe` 2

    H.it "encodes a wrapped int32 literal without crashing" $ do
      let wrapped = TermWrap (WrappedTerm (Name "test.Count") (Terms.int32 42))
      shouldSucceed (mapError $ ShaclCoder.encodeTerm testSubject wrapped 0 testGraph)

 H.describe "Shacl.Coder.encodeLiteralType (#880)" $ do

    H.it "maps decimal to a constrained shape (xsd:decimal)" $ do
      ShaclModel.commonPropertiesConstraints (ShaclCoder.encodeLiteralType LiteralTypeDecimal)
        `H.shouldNotBe` S.empty

 H.describe "Shacl.Coder.encodeType on polymorphic types (#881)" $ do

    H.it "encodes a forall record, with the bound variable unconstrained" $ do
      let box = TypeForall (ForallType (Name "a") (TypeRecord [
                  FieldType (Name "id") (TypeLiteral LiteralTypeString),
                  FieldType (Name "content") (TypeVariable (Name "a"))]))
      case mapError $ ShaclCoder.encodeType (Name "test.Box") box testContext of
        Left e -> H.expectationFailure $ "encodeType failed: " ++ e
        Right props -> ShaclModel.commonPropertiesConstraints props `H.shouldNotBe` S.empty

    H.it "encodes an applied type as its function (sh:node Box)" $ do
      let applied = TypeApplication (ApplicationType (TypeVariable (Name "test.Box")) (TypeVariable (Name "test.Item")))
          direct = TypeVariable (Name "test.Box")
      (mapError $ ShaclCoder.encodeType (Name "test.Shipment") applied testContext)
        `H.shouldBe` (mapError $ ShaclCoder.encodeType (Name "test.Shipment") direct testContext)

 H.describe "Shacl.Coder.encodeType on Type.Wrap (#654 Bug B)" $ do

    -- Bug B: encodeType's _Type_wrap case collapsed to `any` (an unconstrained shape),
    -- discarding the inner type. Fixed by normalizing to a single-field record type
    -- (wrapTypeToRecord) and dispatching through the existing _Type_record path, so the
    -- inner type's constraint (e.g. xsd:string) is preserved on the "value" property.
    H.it "encodes wrap(string) as a constrained shape, not an empty 'any'" $ do
      let wrapped = TypeWrap (TypeLiteral LiteralTypeString)
      case mapError $ ShaclCoder.encodeType (Name "test.MyId") wrapped testContext of
        Left e -> H.expectationFailure $ "encodeType failed: " ++ e
        Right props -> ShaclModel.commonPropertiesConstraints props `H.shouldNotBe` S.empty

 -- Regression test for #751 Bug 3: a bare set<X> field inherited the enclosing field's minCount 1,
 -- so an empty set failed validation. encodeFieldType's _Type_set arm now forces minCount 0 (an
 -- empty set is valid), matching the optional arm. maxCount stays unbounded.
 H.describe "Shacl.Coder.encodeFieldType on bare set<X> (#751 Bug 3)" $ do

    H.it "gives a bare set<string> field minCount 0, not the inherited 1" $ do
      let ft = FieldType (Name "tags") (TypeSet (TypeLiteral LiteralTypeString))
      -- encodeFieldType's 4th arg (cx) is polymorphic (t0) and unused for this path; () avoids an
      -- ambiguous-type default. The 2nd arg (Just 0) is sh:order, unrelated to minCount.
      case mapError $ ShaclCoder.encodeFieldType (Name "test.MyRecord") (Just 0) ft () of
        Left e -> H.expectationFailure $ "encodeFieldType failed: " ++ e
        Right def -> do
          let constraints = S.toList $ ShaclModel.propertyShapeConstraints
                              $ ShaclModel.definitionTarget def
              minCounts = [n | ShaclModel.PropertyShapeConstraintMinCount n <- constraints]
          -- the only minCount present (if any) must be 0 — never the inherited 1
          minCounts `H.shouldSatisfy` all (== 0)
          -- and it must not carry minCount 1 (the bug's symptom)
          minCounts `H.shouldSatisfy` notElem 1

 -- #879: a union variant is detected by the presence of its property, so its sh:xone branch must require
 -- the property (minCount 1) whatever the payload type, while a record field keeps optional/set cardinality.
 H.describe "Shacl.Coder union variants with optional or set payloads (#879)" $ do

    let minCountsOf order ty =
          case mapError $ ShaclCoder.encodeFieldType (Name "test.U") order (FieldType (Name "v") ty) () of
            Left e -> error ("encodeFieldType failed: " ++ e)
            Right def -> [n | ShaclModel.PropertyShapeConstraintMinCount n
                                <- S.toList $ ShaclModel.propertyShapeConstraints $ ShaclModel.definitionTarget def]
        str = TypeLiteral LiteralTypeString

    H.it "requires an optional-typed variant's property (minCount 1)" $
      minCountsOf Nothing (TypeOptional str) `H.shouldBe` [1]

    H.it "requires a set-typed variant's property (minCount 1)" $
      minCountsOf Nothing (TypeSet str) `H.shouldBe` [1]

    H.it "keeps minCount 0 for an optional-typed record field" $
      minCountsOf (Just 0) (TypeOptional str) `H.shouldBe` [0]

    let variantTriples term =
          case mapError $ ShaclCoder.encodeTerm testSubject
                 (TermInject (Injection (Name "test.U") (Field (Name "v") term))) 0 testGraph of
            Left e -> error ("encodeTerm failed: " ++ e)
            Right (descs, _) -> S.size $ Rdf.unGraph $ Rdf.descriptionGraph $ head descs

    -- rdf:type for the union, the variant's property triple, and rdf:type for the marker node
    H.it "emits the variant property for a none payload" $
      variantTriples (TermOptional Nothing) `H.shouldBe` 3

    H.it "emits the variant property for an empty-set payload" $
      variantTriples (TermSet S.empty) `H.shouldBe` 3

 -- Regression test for #751 Bug 1: the serializer dropped anonymous shape references (default `[]`),
 -- and the union encoding consists solely of `sh:xone` over anonymous inline node shapes, so union
 -- shapes enforced nothing. Anonymous references now get deterministic blank nodes, and sh:xone (like
 -- sh:and/sh:or) is emitted as a single SHACL list rather than one triple per shape.
 H.describe "ShaclRdf serialization of union shapes (#751 Bug 1)" $ do

    H.it "emits sh:xone as one list of anonymous node shapes, each carrying its own constraints" $ do
      let ut = TypeUnion [
                 FieldType (Name "a") (TypeLiteral LiteralTypeString),
                 FieldType (Name "b") (TypeLiteral (LiteralTypeInteger IntegerTypeInt32))]
      case mapError $ ShaclCoder.encodeType (Name "test.MyUnion") ut testContext of
        Left e -> H.expectationFailure $ "encodeType failed: " ++ e
        Right props -> do
          let triples = ShaclRdf.commonPropertiesToTriples testSubject props
              xones = objectsOf triples testSubject (sh "xone")
          -- exactly one sh:xone triple (the bug's symptom was zero)
          length xones `H.shouldBe` 1
          case listMembers triples (head xones) of
            Nothing -> H.expectationFailure "sh:xone object is not a well-formed RDF list"
            Just members -> do
              length members `H.shouldBe` 2
              mapM_ (\m -> case m of
                Rdf.NodeBnode b -> do
                  let r = Rdf.ResourceBnode b
                  objectsOf triples r (rdf "type") `H.shouldBe` [Rdf.NodeIri (sh "NodeShape")]
                  objectsOf triples r (sh "property") `H.shouldNotBe` []
                _ -> H.expectationFailure $ "expected a blank node member, got " ++ show m) members
          -- every blank node label is valid in N-Triples
          bnodeLabels triples `H.shouldSatisfy` all validLabel

    H.it "emits an anonymous sh:property shape on a blank node instead of dropping it" $ do
      let ps = ShaclModel.PropertyShape {
                 ShaclModel.propertyShapeCommon = emptyCommon,
                 ShaclModel.propertyShapeConstraints = S.empty,
                 ShaclModel.propertyShapeDefaultValue = Nothing,
                 ShaclModel.propertyShapeDescription = Rdf.LangStrings mempty,
                 ShaclModel.propertyShapeName = Rdf.LangStrings mempty,
                 ShaclModel.propertyShapeOrder = Nothing,
                 ShaclModel.propertyShapePath = Rdf.Iri "urn:example:p"}
          cc = ShaclModel.CommonConstraintProperty (S.singleton (ShaclModel.ReferenceAnonymous ps))
          triples = ShaclRdf.commonConstraintToTriples testSubject cc
      case objectsOf triples testSubject (sh "property") of
        [Rdf.NodeBnode b] ->
          objectsOf triples (Rdf.ResourceBnode b) (sh "path") `H.shouldBe` [Rdf.NodeIri (Rdf.Iri "urn:example:p")]
        os -> H.expectationFailure $ "expected one blank node sh:property object, got " ++ show os

 -- Regression tests for #832: inline-definition references (an inline shape with its own IRI) were
 -- handled only under sh:property; under sh:node/sh:not they emitted nothing, and under sh:and/sh:or/
 -- sh:xone the member silently dropped out of the list.
 H.describe "ShaclRdf serialization of definition references (#832)" $ do

    H.it "emits sh:node to the definition's IRI, with the definition's own shape triples" $ do
      let triples = ShaclRdf.commonConstraintToTriples testSubject
            (ShaclModel.CommonConstraintNode (S.singleton (ShaclModel.ReferenceDefinition defB)))
      objectsOf triples testSubject (sh "node") `H.shouldBe` [Rdf.NodeIri iriB]
      assertDefinitionTriples triples

    H.it "emits sh:not to the definition's IRI, with the definition's own shape triples" $ do
      let triples = ShaclRdf.commonConstraintToTriples testSubject
            (ShaclModel.CommonConstraintNot (S.singleton (ShaclModel.ReferenceDefinition (shapeDef))))
      objectsOf triples testSubject (sh "not") `H.shouldBe` [Rdf.NodeIri iriB]
      assertDefinitionTriples triples

    mapM_ (\(name, mk) ->
      H.it ("keeps a definition member in the sh:" ++ name ++ " list") $ do
        let refs = S.fromList [ShaclModel.ReferenceNamed (Rdf.Iri "urn:example:A"),
                               ShaclModel.ReferenceDefinition shapeDef]
            triples = ShaclRdf.commonConstraintToTriples testSubject (mk refs)
        case objectsOf triples testSubject (sh name) of
          [l] -> case listMembers triples l of
            Nothing -> H.expectationFailure "object is not a well-formed RDF list"
            Just members -> do
              length members `H.shouldBe` 2
              members `H.shouldSatisfy` elem (Rdf.NodeIri iriB)
              members `H.shouldSatisfy` elem (Rdf.NodeIri (Rdf.Iri "urn:example:A"))
          os -> H.expectationFailure $ "expected one sh:" ++ name ++ " triple, got " ++ show os
        assertDefinitionTriples triples)
      [("and", ShaclModel.CommonConstraintAnd), ("or", ShaclModel.CommonConstraintOr),
       ("xone", ShaclModel.CommonConstraintXone)]

 -- Regression tests for #838: a qualified value shape constraint serialized to zero triples.
 H.describe "ShaclRdf serialization of qualified value shapes (#838)" $ do

    mapM_ (\(name, mkRef, check) ->
      H.it ("emits sh:qualifiedValueShape, counts and disjoint flag over a " ++ name ++ " reference") $ do
        let q = ShaclModel.QualifiedValueShape {
                  ShaclModel.qualifiedValueShapeQualifiedValueShape = mkRef,
                  ShaclModel.qualifiedValueShapeQualifiedMaxCount = 5,
                  ShaclModel.qualifiedValueShapeQualifiedMinCount = 2,
                  ShaclModel.qualifiedValueShapeQualifiedValueShapesDisjoint = Just True}
            triples = ShaclRdf.propertyShapeConstraintToTriples testSubject
              (ShaclModel.PropertyShapeConstraintQualifiedValueShape q)
        objectsOf triples testSubject (sh "qualifiedMinCount") `H.shouldBe` [intLit "2"]
        objectsOf triples testSubject (sh "qualifiedMaxCount") `H.shouldBe` [intLit "5"]
        objectsOf triples testSubject (sh "qualifiedValueShapesDisjoint") `H.shouldBe`
          [Rdf.NodeLiteral $ Rdf.Literal "true" (Rdf.Iri "http://www.w3.org/2001/XMLSchema#boolean") Nothing]
        check triples (objectsOf triples testSubject (sh "qualifiedValueShape")))
      [("named", ShaclModel.ReferenceNamed iriB, \_ os -> os `H.shouldBe` [Rdf.NodeIri iriB]),
       ("anonymous", ShaclModel.ReferenceAnonymous (ShaclModel.ShapeNode nodeB), \triples os -> case os of
          [Rdf.NodeBnode b] ->
            objectsOf triples (Rdf.ResourceBnode b) (sh "datatype") `H.shouldBe` [Rdf.NodeIri strIri]
          _ -> H.expectationFailure $ "expected one blank node object, got " ++ show os),
       ("definition", ShaclModel.ReferenceDefinition shapeDef, \triples os -> do
          os `H.shouldBe` [Rdf.NodeIri iriB]
          assertDefinitionTriples triples)]

    H.it "omits sh:qualifiedValueShapesDisjoint when unset" $ do
      let q = ShaclModel.QualifiedValueShape {
                ShaclModel.qualifiedValueShapeQualifiedValueShape = ShaclModel.ReferenceNamed iriB,
                ShaclModel.qualifiedValueShapeQualifiedMaxCount = 1,
                ShaclModel.qualifiedValueShapeQualifiedMinCount = 0,
                ShaclModel.qualifiedValueShapeQualifiedValueShapesDisjoint = Nothing}
          triples = ShaclRdf.propertyShapeConstraintToTriples testSubject
            (ShaclModel.PropertyShapeConstraintQualifiedValueShape q)
      objectsOf triples testSubject (sh "qualifiedValueShapesDisjoint") `H.shouldBe` []

 -- Regression tests for #751 Bug 2: sh:in was emitted as N parallel triples (a conjunction, hence
 -- unsatisfiable for N > 1), and sh:languageIn was dropped. Both must be a single SHACL list.
 H.describe "ShaclRdf serialization of list-valued constraints (#751 Bug 2)" $ do

    H.it "emits sh:in as a single RDF list, not one triple per value" $ do
      let vals = [lit "x", lit "y", lit "z"]
          triples = ShaclRdf.commonConstraintToTriples testSubject (ShaclModel.CommonConstraintIn vals)
          ins = objectsOf triples testSubject (sh "in")
      length ins `H.shouldBe` 1
      listMembers triples (head ins) `H.shouldBe` Just vals
      bnodeLabels triples `H.shouldSatisfy` all validLabel

    H.it "emits an empty sh:in as rdf:nil" $ do
      let triples = ShaclRdf.commonConstraintToTriples testSubject (ShaclModel.CommonConstraintIn [])
      triples `H.shouldBe` [Rdf.Triple testSubject (sh "in") (Rdf.NodeIri (rdf "nil"))]

    H.it "emits sh:languageIn as a single RDF list of language tags" $ do
      let tags = S.fromList [Rdf.LanguageTag "en", Rdf.LanguageTag "fr"]
          triples = ShaclRdf.commonConstraintToTriples testSubject (ShaclModel.CommonConstraintLanguageIn tags)
          lis = objectsOf triples testSubject (sh "languageIn")
      length lis `H.shouldBe` 1
      listMembers triples (head lis) `H.shouldBe` Just [lit "en", lit "fr"]
  where
    iriB = Rdf.Iri "urn:example:B"
    strIri = Rdf.Iri "http://www.w3.org/2001/XMLSchema#string"
    nodeB = ShaclModel.NodeShape {
      ShaclModel.nodeShapeCommon = emptyCommon {
        ShaclModel.commonPropertiesConstraints = S.singleton (ShaclModel.CommonConstraintDatatype strIri)}}
    defB = ShaclModel.Definition iriB nodeB
    shapeDef = ShaclModel.Definition iriB (ShaclModel.ShapeNode nodeB)
    assertDefinitionTriples triples = do
      let r = Rdf.ResourceIri iriB
      objectsOf triples r (rdf "type") `H.shouldBe` [Rdf.NodeIri (sh "NodeShape")]
      objectsOf triples r (sh "datatype") `H.shouldBe` [Rdf.NodeIri strIri]
    testSubject = Rdf.ResourceIri $ Rdf.Iri "urn:example:1"
    enumInstance = injectUnit (Name "test.Color") (Name "red")
    sh local = Rdf.Iri $ "http://www.w3.org/ns/shacl#" ++ local
    rdf local = Rdf.Iri $ "http://www.w3.org/1999/02/22-rdf-syntax-ns#" ++ local
    intLit s = Rdf.NodeLiteral $ Rdf.Literal s (Rdf.Iri "http://www.w3.org/2001/XMLSchema#integer") Nothing
    lit s = Rdf.NodeLiteral $ Rdf.Literal s (Rdf.Iri "http://www.w3.org/2001/XMLSchema#string") Nothing
    objectsOf triples s p = [Rdf.tripleObject t | t <- triples, Rdf.tripleSubject t == s, Rdf.triplePredicate t == p]
    -- Follow an RDF collection from its head, returning its members if it is well-formed
    listMembers triples n
      | n == Rdf.NodeIri (rdf "nil") = Just []
      | otherwise = case n of
          Rdf.NodeBnode b -> case (objectsOf triples r (rdf "first"), objectsOf triples r (rdf "rest")) of
              ([x], [rest]) -> (x :) <$> listMembers triples rest
              _ -> Nothing
            where r = Rdf.ResourceBnode b
          _ -> Nothing
    bnodeLabels triples = Y.catMaybes $ concat
      [[bnodeOfResource (Rdf.tripleSubject t), bnodeOfNode (Rdf.tripleObject t)] | t <- triples]
    bnodeOfResource r = case r of
      Rdf.ResourceBnode (Rdf.BlankNode l) -> Just l
      _ -> Nothing
    bnodeOfNode n = case n of
      Rdf.NodeBnode (Rdf.BlankNode l) -> Just l
      _ -> Nothing
    validLabel l = not (null l) && all (\c -> C.isAscii c && (C.isAlphaNum c || c == '_' || c == '-')) l
      && head l /= '-' && last l /= '-'
    emptyCommon = ShaclModel.CommonProperties {
      ShaclModel.commonPropertiesConstraints = S.empty,
      ShaclModel.commonPropertiesDeactivated = Nothing,
      ShaclModel.commonPropertiesMessage = Rdf.LangStrings mempty,
      ShaclModel.commonPropertiesSeverity = ShaclModel.SeverityInfo,
      ShaclModel.commonPropertiesTargetClass = S.empty,
      ShaclModel.commonPropertiesTargetNode = S.empty,
      ShaclModel.commonPropertiesTargetObjectsOf = S.empty,
      ShaclModel.commonPropertiesTargetSubjectsOf = S.empty}
