-- | Regression tests for mixed modules in 'generateSourceFiles' (#649, #380).
--
-- #649: 'generateSourceFiles' used to run a module with both type and term definitions
-- through two passes, each producing a complete file for the same per-module path, and
-- combined the results with an unkeyed concatenation. Every driver that writes each entry
-- to its path in list order (e.g. 'Hydra.Generation.writePair') had the term-pass entry
-- silently overwrite the type-pass entry, dropping the module's types from the generated
-- file. A downstream user hit this on Python.
--
-- #380: the first fix text-concatenated the two complete files, which happened to be valid
-- Python but gave every other module-per-file target two headers. Now a mixed module is
-- printed by exactly one coder call, with its types followed by its terms, and two different
-- results for one path are an error.
--
-- These tests drive 'Hydra.Core.Codegen.generateSourceFiles' directly with the real coders.

module Hydra.GenerateSourceFilesSpec where

import Hydra.Kernel
import Hydra.Core.Overlay.Haskell.Bootstrap (bootstrapGraph)
import qualified Hydra.Core.Codegen as CodeGeneration
import Hydra.Generation (showError)
import Hydra.ExtGeneration (moduleToLispDialect)
import Hydra.Haskell.Coder (moduleToHaskell)
import Hydra.Haskell.Language (haskellLanguage)
import Hydra.Java.Coder (moduleToJava)
import Hydra.Java.Language (javaLanguage)
import Hydra.Lisp.Language (clojureLanguage, commonLispLanguage, emacsLispLanguage, schemeLanguage)
import qualified Hydra.Lisp.Syntax as LispSyntax
import Hydra.Python.Coder (moduleToPython)
import Hydra.Python.Language (pythonLanguage)
import Hydra.Scala.Coder (moduleToScala)
import Hydra.Scala.Language (scalaLanguage)
import Hydra.Typescript.Coder (moduleToTypeScript)
import Hydra.Typescript.Language (typeScriptLanguage)
import Hydra.Core.Packaging (Module(..), ModuleName(..), Definition(..), TypeDefinition(..), TermDefinition(..))
import Hydra.Core.Model (Name(..), Type(..), TypeScheme(..), FieldType(..), LiteralType(..), Literal(..), Term(..),
  Injection(..), Field(..))
import Hydra.Core.Typing (TermSignature(..), Result(..))
import Hydra.TestUtils (testContext)

import qualified Data.List as L
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Test.Hspec as H
import qualified Test.HUnit.Lang as HL


type Printer = Module -> [Definition] -> InferenceContext -> Graph -> Either Error (M.Map FilePath String)

-- | A target under test: its name, coder, language, whether it emits one file per module, a
-- marker which a well-formed file contains exactly once (its header), and how the target spells
-- the record type test.GenerateSourceFiles.Rec.
data Target = Target String Printer Language Bool String String

targets :: [Target]
targets =
  [ Target "haskell" (moduleToHaskell S.empty) haskellLanguage True generatedMarker "Rec"
  , Target "python" (moduleToPython S.empty) pythonLanguage True generatedMarker "Rec"
  , Target "scala" (moduleToScala S.empty) scalaLanguage True "package " "Rec"
  , Target "typescript" (moduleToTypeScript S.empty) typeScriptLanguage True generatedMarker "Rec"
  , Target "clojure" (moduleToLispDialect LispSyntax.DialectClojure "clj" S.empty) clojureLanguage True generatedMarker lispRec
  , Target "scheme" (moduleToLispDialect LispSyntax.DialectScheme "scm" S.empty) schemeLanguage True generatedMarker lispRec
  , Target "common-lisp" (moduleToLispDialect LispSyntax.DialectCommonLisp "lisp" S.empty) commonLispLanguage True generatedMarker lispRec
  , Target "emacs-lisp" (moduleToLispDialect LispSyntax.DialectEmacsLisp "el" S.empty) emacsLispLanguage True generatedMarker lispRec
  , Target "java" (moduleToJava S.empty) javaLanguage False generatedMarker "Rec" ]

-- | The Lisp coder names a type by its whole qualified name, in lower snake case.
lispRec :: String
lispRec = "test_generate_source_files_rec"

generatedMarker :: String
generatedMarker = "automatically generated"

stringType :: Type
stringType = TypeLiteral LiteralTypeString

typeDef :: String -> Type -> Definition
typeDef n t = DefinitionType $ TypeDefinition (Name n) Nothing (TypeScheme [] t M.empty)

termDef :: String -> Type -> Term -> Definition
termDef n t body = DefinitionTerm $ TermDefinition (Name n) Nothing
  (Just (TermSignature [] [] (Result Nothing t Nothing))) body

-- | A mixed module: a record type, a union type, a string term, and a term injecting into the union.
mixedModule :: Module
mixedModule = Module (ModuleName "test.GenerateSourceFiles") Nothing []
  [ typeDef "test.GenerateSourceFiles.Rec" (TypeRecord [FieldType (Name "value") stringType])
  , typeDef "test.GenerateSourceFiles.Shape"
      (TypeUnion [FieldType (Name "circle") stringType, FieldType (Name "square") stringType])
  , termDef "test.GenerateSourceFiles.defaultShape" (TypeVariable (Name "test.GenerateSourceFiles.Shape"))
      (TermInject (Injection (Name "test.GenerateSourceFiles.Shape")
        (Field (Name "circle") (TermLiteral (LiteralString "round")))))
  , termDef "test.GenerateSourceFiles.greet" stringType (TermLiteral (LiteralString "hello"))
  ]

pureTypeModule :: Module
pureTypeModule = Module (ModuleName "test.generateSourceFiles.types") Nothing []
  [ typeDef "test.generateSourceFiles.types.Point" (TypeRecord [FieldType (Name "label") stringType]) ]

pureTermModule :: Module
pureTermModule = Module (ModuleName "test.generateSourceFiles.terms") Nothing []
  [ termDef "test.generateSourceFiles.terms.answer" stringType (TermLiteral (LiteralString "42")) ]

generate :: Target -> [Module] -> Either Error [(String, String)]
generate (Target _ printer lang _ _ _) mods =
  CodeGeneration.generateSourceFiles printer lang False bootstrapGraph [] mods testContext

withFiles :: Either Error [(String, String)] -> ([(String, String)] -> H.Expectation) -> H.Expectation
withFiles result k = case result of
  Left err -> HL.assertFailure (showError err)
  Right files -> k files

occurrences :: String -> String -> Int
occurrences needle hay = L.length $ L.filter (L.isPrefixOf needle) (L.tails hay)

spec :: H.Spec
spec = do
  H.describe "generateSourceFiles prints a mixed module once (#649, #380)" $
    mapM_ targetSpec targets

targetSpec :: Target -> H.Spec
targetSpec target@(Target name _ _ perModule marker recName) = H.describe name $ do
  H.it "keeps both the type and the term definitions of a mixed module (#649)" $
    withFiles (generate target [mixedModule]) $ \files -> do
      let content = L.concatMap snd files
      -- "square" occurs only in the Shape union type; "Shape" itself also occurs in defaultShape
      (recName, L.isInfixOf recName content) `H.shouldBe` (recName, True)
      ("square", L.isInfixOf "square" content) `H.shouldBe` ("square", True)
      ("greet", L.isInfixOf "greet" content) `H.shouldBe` ("greet", True)
  H.it "emits each file of a mixed module with a single header" $
    withFiles (generate target [mixedModule]) $ \files -> do
      if perModule then L.length files `H.shouldBe` 1 else return ()
      mapM_ (\(path, content) -> (path, occurrences marker content) `H.shouldBe` (path, 1)) files
  H.it "produces no duplicate paths for pure-type, pure-term, and mixed modules together" $
    withFiles (generate target [pureTypeModule, pureTermModule, mixedModule]) $ \files -> do
      let paths = map fst files
      L.length paths `H.shouldBe` S.size (S.fromList paths)
      if perModule then L.length paths `H.shouldBe` 3 else return ()
