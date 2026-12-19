
module Hydra.Sources.Yaml.Serde where

-- Standard imports for term-level sources outside of the kernel
import Hydra.Kernel
import           Hydra.Core.Overlay.Haskell.Bootstrap (unqualifiedDep, descriptionMetadata)
import qualified Hydra.Core.Dsl.Lib.Strings                as Strings
import qualified Hydra.Sources.Kernel.Terms.Formatting                as Formatting
import           Hydra.Core.Overlay.Haskell.Dsl.Phantoms                   as Phantoms
import qualified Hydra.Core.Dsl.Lib.Chars                  as Chars
import qualified Hydra.Core.Dsl.Lib.Equality               as Equality
import qualified Hydra.Core.Dsl.Lib.Ordering as Ordering
import qualified Hydra.Core.Dsl.Lib.Lists                  as Lists
import qualified Hydra.Core.Dsl.Lib.Logic                  as Logic
import qualified Hydra.Core.Dsl.Lib.Literals               as Literals
import qualified Hydra.Core.Dsl.Lib.Maps                   as Maps
import qualified Hydra.Core.Dsl.Lib.Optionals                 as Optionals
import qualified Hydra.Core.Dsl.Lib.Pairs                  as Pairs
import qualified Hydra.Core.Overlay.Haskell.Dsl.Terms                           as Terms
import qualified Hydra.Core.Overlay.Haskell.Dsl.Types                           as Types
import qualified Hydra.Sources.Kernel.Types.All            as KernelTypes
import           Prelude hiding ((++))
import qualified Data.List                                 as L
import qualified Data.Map                                  as M
import qualified Data.Set                                  as S

import qualified Hydra.Core.Yaml.Model as YM


ns :: ModuleName
ns = ModuleName "hydra.ext.yaml.serde"

define :: String -> TypedTerm a -> TypedTermDefinition a
define = definitionInModuleName ns

module_ :: Module
module_ = Module {
            moduleName = ns,
            moduleDefinitions = definitions,
            moduleDependencies = unqualifiedDep <$> [
              ModuleName "hydra.core.formatting", ModuleName "hydra.core.lib.chars",
              ModuleName "hydra.core.lib.equality", ModuleName "hydra.core.lib.lists",
              ModuleName "hydra.core.lib.literals", ModuleName "hydra.core.lib.logic",
              ModuleName "hydra.core.lib.maps", ModuleName "hydra.core.lib.optionals",
              ModuleName "hydra.core.lib.ordering", ModuleName "hydra.core.lib.pairs",
              ModuleName "hydra.core.lib.strings", ModuleName "hydra.core.yaml.model"],
            moduleMetadata = descriptionMetadata (Just "Native YAML serialization: YAML Node to String")}
  where
    definitions = [
      toDefinition escapeSingleQuotes,
      toDefinition hasLeadingTrailingSpace,
      toDefinition hydraYamlToString,
      toDefinition indentString,
      toDefinition isDecimalString,
      toDefinition looksLikeNumber,
      toDefinition needsQuoting,
      toDefinition writeMappingEntry,
      toDefinition writeMappingEntryInline,
      toDefinition writeNode,
      toDefinition writeNodeInline,
      toDefinition writeScalar,
      toDefinition writeSequenceItem,
      toDefinition writeString,
      toDefinition yamlReservedWords,
      toDefinition yamlSpecialChars]

-- | Escape single quotes by doubling them
escapeSingleQuotes :: TypedTermDefinition (String -> String)
escapeSingleQuotes = define "escapeSingleQuotes" $
  doc "Escape single quotes by doubling them" $
  "s" ~>
  "squote" <~ int32 39 $  -- '\''
  Strings.fromList $ Lists.bind (Strings.toList $ var "s")
    ("c" ~> Logic.ifElse (Equality.equal (var "c") (var "squote"))
      (list [var "squote", var "squote"])
      (list [var "c"]))

-- | Check if a string has leading or trailing whitespace
hasLeadingTrailingSpace :: TypedTermDefinition (String -> Bool)
hasLeadingTrailingSpace = define "hasLeadingTrailingSpace" $
  doc "Check if a string has leading or trailing whitespace" $
  "s" ~>
  "chars" <~ Strings.toList (var "s") $
  Logic.or
    (Optionals.withDefault false (Optionals.map (lambda "c" $ Chars.isSpace (var "c")) (Lists.head (var "chars"))))
    (Optionals.withDefault false (Optionals.map (lambda "c" $ Chars.isSpace (var "c")) (Lists.last (var "chars"))))

-- | Serialize a YAML node to a string
hydraYamlToString :: TypedTermDefinition (YM.Node -> String)
hydraYamlToString = define "hydraYamlToString" $
  doc "Serialize a YAML node to a string" $
  lambda "node" $ writeNode @@ var "node"

-- | Indent all lines of a string by 2 spaces
indentString :: TypedTermDefinition (String -> String)
indentString = define "indentString" $
  doc "Indent all lines of a string by 2 spaces" $
  "s" ~>
  Strings.concat $ Lists.map
    ("line" ~> Logic.ifElse (Strings.isEmpty $ var "line")
      (string "")
      (Strings.concat $ list [string "  ", var "line", string "\n"]))
    (Formatting.lines @@ var "s")

-- | Check if a list of character codes represents a decimal number (digits.digits)
isDecimalString :: TypedTermDefinition ([Int] -> Bool)
isDecimalString = define "isDecimalString" $
  doc "Check if character codes represent a decimal number" $
  "chars" ~>
  "dotCode" <~ int32 46 $  -- '.'
  "parts" <~ Lists.span ("c" ~> Logic.not (Equality.equal (var "c") (var "dotCode"))) (var "chars") $
  "before" <~ Pairs.first (var "parts") $
  "afterWithDot" <~ Pairs.second (var "parts") $
  -- Must have something before the dot
  Logic.ifElse (Lists.isEmpty $ var "before") false $
  -- Must have the dot
  Logic.ifElse (Lists.isEmpty $ var "afterWithDot") false $
  -- Drop the dot
  "after" <~ Lists.drop (int32 1) (var "afterWithDot") $
  -- Must have something after the dot
  Logic.ifElse (Lists.isEmpty $ var "after") false $
  -- Both parts must be all digits
  "isDigitFn" <~ ("c" ~> Logic.and
    (Ordering.gte (var "c") (int32 48))
    (Ordering.lte (var "c") (int32 57))) $
  Logic.and
    (Lists.isEmpty (Lists.filter ("c" ~> Logic.not (var "isDigitFn" @@ var "c")) (var "before")))
    (Lists.isEmpty (Lists.filter ("c" ~> Logic.not (var "isDigitFn" @@ var "c")) (var "after")))

-- | Check if a string looks like a number
looksLikeNumber :: TypedTermDefinition (String -> Bool)
looksLikeNumber = define "looksLikeNumber" $
  doc "Check if a string looks like a number" $
  "s" ~>
  "chars" <~ Strings.toList (var "s") $
  Optionals.withDefault false $ Optionals.map
    (lambda "p" $ lets [
      "firstCh">: Pairs.first (var "p"),
      "tailCh">: Pairs.second (var "p"),
      -- Handle leading minus
      "rest">: Logic.ifElse (Equality.equal (var "firstCh") (int32 45))  -- '-'
        (var "tailCh")
        (var "chars"),
      "isDigitFn">: "c" ~> Logic.and
        (Ordering.gte (var "c") (int32 48))   -- '0'
        (Ordering.lte (var "c") (int32 57)),  -- '9'
      "allDigits">: Logic.and
        (Logic.not (Lists.isEmpty (var "rest")))
        (Lists.isEmpty (Lists.filter
          ("c" ~> Logic.not (var "isDigitFn" @@ var "c"))
          (var "rest")))] $
      Logic.ifElse (var "allDigits") true $
      -- Decimal?
      isDecimalString @@ var "rest")
    (Lists.uncons (var "chars"))

-- | Check if a string needs quoting in YAML
needsQuoting :: TypedTermDefinition (String -> Bool)
needsQuoting = define "needsQuoting" $
  doc "Check if a string needs quoting in YAML" $
  "s" ~>
  -- Empty string needs quoting
  Logic.ifElse (Strings.isEmpty $ var "s") true $
  -- Reserved words need quoting
  Logic.ifElse (Lists.member (var "s") (var "hydra.ext.yaml.serde.yamlReservedWords" :: TypedTerm [String])) true $
  -- Looks like a number needs quoting
  Logic.ifElse (looksLikeNumber @@ var "s") true $
  -- Contains special characters needs quoting
  "chars" <~ Strings.toList (var "s") $
  "specials" <~ Strings.toList (var "hydra.ext.yaml.serde.yamlSpecialChars" :: TypedTerm String) $
  "hasSpecial" <~ Logic.not (Lists.isEmpty (Lists.filter
    ("c" ~> Lists.member (var "c" :: TypedTerm Int) (var "specials"))
    (var "chars"))) $
  Logic.ifElse (var "hasSpecial") true $
  -- Leading or trailing space needs quoting
  hasLeadingTrailingSpace @@ var "s"

-- | Write a mapping entry in block style (key: value\n)
writeMappingEntry :: TypedTermDefinition ((YM.Node, YM.Node) -> String)
writeMappingEntry = define "writeMappingEntry" $
  doc "Write a mapping entry in block style" $
  "entry" ~>
  "key" <~ Pairs.first (var "entry") $
  "value" <~ Pairs.second (var "entry") $
  match YM._Node (var "value") Nothing [
    YM._Node_scalar>>: "s" ~> Strings.concat $ list [writeNodeInline @@ var "key", string ": ", writeScalar @@ var "s", string "\n"],
    YM._Node_sequence>>: "items" ~>
      Logic.ifElse (Lists.isEmpty $ var "items")
        (Strings.concat $ list [writeNodeInline @@ var "key", string ": []\n"])
        (Strings.concat $ list [writeNodeInline @@ var "key", string ":\n", indentString @@ (writeNode @@ var "value")]),
    YM._Node_mapping>>: "m" ~>
      Logic.ifElse (Equality.equal (Maps.size (var "m" :: TypedTerm (M.Map YM.Node YM.Node))) (int32 0))
        (Strings.concat $ list [writeNodeInline @@ var "key", string ": {}\n"])
        (Strings.concat $ list [writeNodeInline @@ var "key", string ":\n", indentString @@ (writeNode @@ var "value")])]

-- | Write a mapping entry for the first item of a sequence element
writeMappingEntryInline :: TypedTermDefinition ((YM.Node, YM.Node) -> String)
writeMappingEntryInline = define "writeMappingEntryInline" $
  doc "Write a mapping entry for the first item of a sequence element" $
  "entry" ~>
  "key" <~ Pairs.first (var "entry") $
  "value" <~ Pairs.second (var "entry") $
  match YM._Node (var "value") Nothing [
    YM._Node_scalar>>: "s" ~> Strings.concat $ list [writeNodeInline @@ var "key", string ": ", writeScalar @@ var "s", string "\n"],
    YM._Node_sequence>>: "items" ~>
      Logic.ifElse (Lists.isEmpty $ var "items")
        (Strings.concat $ list [writeNodeInline @@ var "key", string ": []\n"])
        (Strings.concat $ list [writeNodeInline @@ var "key", string ":\n", indentString @@ (writeNode @@ var "value")]),
    YM._Node_mapping>>: "m" ~>
      Logic.ifElse (Equality.equal (Maps.size (var "m" :: TypedTerm (M.Map YM.Node YM.Node))) (int32 0))
        (Strings.concat $ list [writeNodeInline @@ var "key", string ": {}\n"])
        (Strings.concat $ list [writeNodeInline @@ var "key", string ":\n", indentString @@ (writeNode @@ var "value")])]

-- | Write a YAML node as a top-level value (block style)
writeNode :: TypedTermDefinition (YM.Node -> String)
writeNode = define "writeNode" $
  doc "Write a YAML node as a top-level value in block style" $
  "node" ~> match YM._Node (var "node") Nothing [
    YM._Node_scalar>>: "s" ~> Strings.concat2 (writeScalar @@ var "s") (string "\n"),
    YM._Node_sequence>>: "items" ~>
      Logic.ifElse (Lists.isEmpty $ var "items")
        (string "[]\n")
        (Strings.concat $ Lists.map (lambda "item" $ writeSequenceItem @@ var "item") (var "items")),
    YM._Node_mapping>>: "m" ~>
      Logic.ifElse (Equality.equal (Maps.size (var "m" :: TypedTerm (M.Map YM.Node YM.Node))) (int32 0))
        (string "{}\n")
        (Strings.concat $ Lists.map (lambda "e" $ writeMappingEntry @@ var "e") (Maps.toList (var "m" :: TypedTerm (M.Map YM.Node YM.Node))))]

-- | Write a node inline (for use as a mapping key)
writeNodeInline :: TypedTermDefinition (YM.Node -> String)
writeNodeInline = define "writeNodeInline" $
  doc "Write a node inline (for use as a mapping key)" $
  "node" ~> match YM._Node (var "node") Nothing [
    YM._Node_scalar>>: "s" ~> writeScalar @@ var "s",
    YM._Node_sequence>>: "items" ~>
      Strings.concat $ list [
        string "[",
        Strings.join (string ", ") (Lists.map (lambda "item" $ writeNodeInline @@ var "item") (var "items")),
        string "]"],
    YM._Node_mapping>>: "m" ~>
      "writeFlowEntry" <~ ("e" ~>
        Strings.concat $ list [
          writeNodeInline @@ (Pairs.first $ var "e"),
          string ": ",
          writeNodeInline @@ (Pairs.second $ var "e")]) $
      Strings.concat $ list [
        string "{",
        Strings.join (string ", ") (Lists.map (var "writeFlowEntry") (Maps.toList (var "m" :: TypedTerm (M.Map YM.Node YM.Node)))),
        string "}"]]

-- | Write a scalar value
writeScalar :: TypedTermDefinition (YM.Scalar -> String)
writeScalar = define "writeScalar" $
  doc "Write a scalar value" $
  "s" ~> match YM._Scalar (var "s") Nothing [
    YM._Scalar_bool>>: "b" ~> Logic.ifElse (var "b") (string "true") (string "false"),
    YM._Scalar_decimal>>: "d" ~> Literals.printDecimal (var "d"),
    YM._Scalar_float>>: "f" ~> Literals.printFloat64 (var "f"),
    YM._Scalar_int>>: "i" ~> Literals.printBigint (var "i"),
    YM._Scalar_null>>: constant (string "null"),
    YM._Scalar_str>>: "str" ~> writeString @@ var "str"]

-- | Write a sequence item in block style
writeSequenceItem :: TypedTermDefinition (YM.Node -> String)
writeSequenceItem = define "writeSequenceItem" $
  doc "Write a sequence item in block style" $
  "node" ~> match YM._Node (var "node") Nothing [
    YM._Node_scalar>>: "s" ~> Strings.concat $ list [string "- ", writeScalar @@ var "s", string "\n"],
    YM._Node_sequence>>: "items" ~>
      Logic.ifElse (Lists.isEmpty $ var "items")
        (string "- []\n")
        (Strings.concat2 (string "-\n") (indentString @@ (writeNode @@ var "node"))),
    YM._Node_mapping>>: "m" ~>
      Logic.ifElse (Equality.equal (Maps.size (var "m" :: TypedTerm (M.Map YM.Node YM.Node))) (int32 0))
        (string "- {}\n")
        ("entries" <~ Maps.toList (var "m" :: TypedTerm (M.Map YM.Node YM.Node)) $
         Optionals.withDefault (string "") $ Optionals.map
           (lambda "p" $ lets [
             "firstEntry">: Pairs.first (var "p"),
             "restEntries">: Pairs.second (var "p"),
             "firstStr">: writeMappingEntryInline @@ var "firstEntry",
             "restStr">: Strings.concat $ Lists.map (lambda "e" $ writeMappingEntry @@ var "e") (var "restEntries")] $
             Strings.concat $ list [string "- ", var "firstStr", indentString @@ var "restStr"])
           (Lists.uncons (var "entries")))]

-- | Write a string value, quoting if necessary
writeString :: TypedTermDefinition (String -> String)
writeString = define "writeString" $
  doc "Write a string value, quoting if necessary" $
  "s" ~>
  Logic.ifElse (needsQuoting @@ var "s")
    (Strings.concat $ list [string "'", escapeSingleQuotes @@ var "s", string "'"])
    (var "s")

-- | YAML reserved words that need quoting
yamlReservedWords :: TypedTermDefinition [String]
yamlReservedWords = define "yamlReservedWords" $
  doc "YAML reserved words that need quoting" $
  list [
    string "true", string "false", string "null", string "~",
    string "yes", string "no", string "on", string "off",
    string "True", string "False", string "Null",
    string "Yes", string "No", string "On", string "Off",
    string "TRUE", string "FALSE", string "NULL",
    string "YES", string "NO", string "ON", string "OFF"]

-- | YAML special characters that trigger quoting
yamlSpecialChars :: TypedTermDefinition String
yamlSpecialChars = define "yamlSpecialChars" $
  doc "YAML special characters that trigger quoting" $
  string ": {}[]#,&*!|>'\"%@`"
