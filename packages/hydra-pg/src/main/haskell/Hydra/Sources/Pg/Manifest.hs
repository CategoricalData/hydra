-- | Package manifest for hydra-pg.
--
-- Owns the property graph DSL sources: the PG model, PG coder, GraphSON,
-- Cypher, GQL, TinkerPop, and Graphviz support. See
-- feature_290_packaging-plan.md, "Sync system redesign / Package manifests".
--
-- Encode/decode meta-sources (hydra.{encode,decode}.pg.*) are synthesized
-- in-memory at runtime (#448) from mainEncodingModules, not loaded from
-- dist/haskell .hs files.

module Hydra.Sources.Pg.Manifest (
  mainModules,
  testModules,
  mainDslModules,
  mainEncodingModules,
) where

import Hydra.Kernel

import qualified Hydra.Sources.Cypher.Features as CypherFeatures
import qualified Hydra.Sources.Cypher.OpenCypher as OpenCypher
import qualified Hydra.Sources.Error.Neo4j as ErrorNeo4j
import qualified Hydra.Sources.Error.Pg as ErrorPg
import qualified Hydra.Sources.Gql.OpenGql as OpenGql
import qualified Hydra.Sources.Gql.PathAlgebra.Expressions as PathAlgebraExpressions
import qualified Hydra.Sources.Gql.PathAlgebra.Syntax as PathAlgebraSyntax
import qualified Hydra.Sources.Graphviz.Coder as GraphvizCoder
import qualified Hydra.Sources.Graphviz.Dot as DotSyntax
import qualified Hydra.Sources.Graphviz.Serde as GraphvizSerde
import qualified Hydra.Sources.Neo4j.Model as Neo4jModel
import qualified Hydra.Sources.Neo4j.Pg as Neo4jPg
import qualified Hydra.Sources.Pg.Coder as PgCoder
import qualified Hydra.Sources.Pg.Graphson.Coder as GraphsonCoder
import qualified Hydra.Sources.Pg.Graphson.Construct as GraphsonConstruct
import qualified Hydra.Sources.Pg.Graphson.Syntax as GraphsonSyntax
import qualified Hydra.Sources.Pg.Graphson.Utils as GraphsonUtils
import qualified Hydra.Sources.Pg.Mapping as PgMapping
import qualified Hydra.Sources.Pg.Model as PgModel
import qualified Hydra.Sources.Pg.Printing as PgPrinting
import qualified Hydra.Sources.Pg.Query as PgQuery
import qualified Hydra.Sources.Pg.Rdf.Environment as PgRdfEnvironment
import qualified Hydra.Sources.Pg.Rdf.Mappings as PgRdfMappings
import qualified Hydra.Sources.Pg.SubtermGraph as PgSubtermGraph
import qualified Hydra.Sources.Pg.SubtypeGraph as PgSubtypeGraph
import qualified Hydra.Sources.Pg.Test.SubtermGraph as PgSubtermGraphTest
import qualified Hydra.Sources.Pg.Test.SubtypeGraph as PgSubtypeGraphTest
import qualified Hydra.Sources.Pg.Test.Suite as PgTestSuite
import qualified Hydra.Sources.Pg.TermsToElements as TermsToElements
import qualified Hydra.Sources.Pg.Utils as PgUtils
import qualified Hydra.Sources.Print.Error.Pg as PrintErrorPg
import qualified Hydra.Sources.Tinkerpop.Examples.Modern as TinkerpopModern
import qualified Hydra.Sources.Tinkerpop.Features as TinkerpopFeatures
import qualified Hydra.Sources.Tinkerpop.Gremlin as Gremlin
import qualified Hydra.Sources.Tinkerpop.Language as TinkerpopLanguage
import qualified Hydra.Sources.Validate.Neo4j as ValidateNeo4j
import qualified Hydra.Sources.Validate.Pg as ValidatePg

mainModules :: [Module]
mainModules = [
  CypherFeatures.module_,
  ErrorNeo4j.module_,
  ErrorPg.module_,
  GraphsonCoder.module_,
  GraphsonConstruct.module_,
  GraphsonSyntax.module_,
  GraphsonUtils.module_,
  GraphvizCoder.module_,
  DotSyntax.module_,
  GraphvizSerde.module_,
  Gremlin.module_,
  Neo4jModel.module_,
  Neo4jPg.module_,
  OpenCypher.module_,
  OpenGql.module_,
  PathAlgebraExpressions.module_,
  PathAlgebraSyntax.module_,
  PgCoder.module_,
  PgMapping.module_,
  PgModel.module_,
  PgPrinting.module_,
  PgQuery.module_,
  PgRdfEnvironment.module_,
  PgRdfMappings.module_,
  PgSubtermGraph.module_,
  PgSubtypeGraph.module_,
  TermsToElements.module_,
  PgUtils.module_,
  PrintErrorPg.module_,
  TinkerpopFeatures.module_,
  TinkerpopLanguage.module_,
  TinkerpopModern.module_,
  ValidateNeo4j.module_,
  ValidatePg.module_]

-- | Modules in this package whose type definitions should produce derived
-- DSL wrapper modules (Hydra/Dsl/<Pkg>/<Name>.hs). Only modules whose
-- derived DSL is actually imported elsewhere are listed — extend the
-- list as new consumers appear.
--
-- Current consumers (as of 2026-05-16):
--   * Hydra.Pg.Dsl.Model — imported by Hydra.Sources.Pg.Rdf.Mappings
--
-- Note: the hand-written DSL modules Hydra.Pg.Overlay.Haskell.Dsl.Mappings and
-- Hydra.Pg.Overlay.Haskell.Dsl.Schemas (used by the genpg demos) are NOT derived
-- from type modules; they live in
-- overlay/haskell/hydra-pg/.../Hydra/Overlay/Haskell/Dsl/Pg/ (#501/#556) and
-- don't go through this list.
mainDslModules :: [Module]
mainDslModules = [
  PgModel.module_]

-- | Type modules whose encode/decode wrappers are synthesized in JSON
-- (#448) and in-memory for universe-seeding. PgModel and PgMapping
-- produce hydra.{encode,decode}.pg.{model,mapping}.
mainEncodingModules :: [Module]
mainEncodingModules = [
  Neo4jModel.module_,
  PgModel.module_,
  PgMapping.module_]

testModules :: [Module]
testModules = [
  PgSubtermGraphTest.module_,
  PgSubtypeGraphTest.module_,
  PgTestSuite.module_]
