<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.subterms

Generated from the kernel test module `hydra.core.test.subterms` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/subterms.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.graph as graph
import hydra.core.lib.eithers as eithers
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.sets as sets
import hydra.core.model as model
import hydra.core.paths as paths
import hydra.core.print.errors as errors
import hydra.core.print.model as print.model
import hydra.core.print.paths as print.paths
import hydra.core.subterms as subterms
import hydra.core.testing as testing
import hydra.core.validate.paths as validate.paths
```

## subterms

### subtermStep round-trip

#### annotatedAnnotation

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{annotatedAnnotation})))
expected: print.paths.subtermStep paths.SubtermStep{annotatedAnnotation}
```

#### annotatedBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{annotatedBody})))
expected: print.paths.subtermStep paths.SubtermStep{annotatedBody}
```

#### applicationArgument

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{applicationArgument})))
expected: print.paths.subtermStep paths.SubtermStep{applicationArgument}
```

#### applicationFunction

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{applicationFunction})))
expected: print.paths.subtermStep paths.SubtermStep{applicationFunction}
```

#### casesCase (named)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{casesCase = model.Name{"foo"}})))
expected: print.paths.subtermStep paths.SubtermStep{casesCase = model.Name{"foo"}}
```

#### casesDefault

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{casesDefault})))
expected: print.paths.subtermStep paths.SubtermStep{casesDefault}
```

#### eitherLeft

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{eitherLeft})))
expected: print.paths.subtermStep paths.SubtermStep{eitherLeft}
```

#### eitherRight

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{eitherRight})))
expected: print.paths.subtermStep paths.SubtermStep{eitherRight}
```

#### injectField (named)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{injectField = model.Name{"bar"}})))
expected: print.paths.subtermStep paths.SubtermStep{injectField = model.Name{"bar"}}
```

#### lambdaBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{lambdaBody})))
expected: print.paths.subtermStep paths.SubtermStep{lambdaBody}
```

#### letBinding (named)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{letBinding = model.Name{"x"}})))
expected: print.paths.subtermStep paths.SubtermStep{letBinding = model.Name{"x"}}
```

#### letBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{letBody})))
expected: print.paths.subtermStep paths.SubtermStep{letBody}
```

#### listElement (indexed)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{listElement = 3:int32})))
expected: print.paths.subtermStep paths.SubtermStep{listElement = 3:int32}
```

#### mapEntry (indexed)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{mapEntry = 0:int32})))
expected: print.paths.subtermStep paths.SubtermStep{mapEntry = 0:int32}
```

#### optionalGiven

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{optionalGiven})))
expected: print.paths.subtermStep paths.SubtermStep{optionalGiven}
```

#### pairFirst

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{pairFirst})))
expected: print.paths.subtermStep paths.SubtermStep{pairFirst}
```

#### pairSecond

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{pairSecond})))
expected: print.paths.subtermStep paths.SubtermStep{pairSecond}
```

#### recordField (named)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{recordField = model.Name{"field"}})))
expected: print.paths.subtermStep paths.SubtermStep{recordField = model.Name{"field"}}
```

#### setElement (indexed)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{setElement = 2:int32})))
expected: print.paths.subtermStep paths.SubtermStep{setElement = 2:int32}
```

#### typeApplicationBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{typeApplicationBody})))
expected: print.paths.subtermStep paths.SubtermStep{typeApplicationBody}
```

#### typeLambdaBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{typeLambdaBody})))
expected: print.paths.subtermStep paths.SubtermStep{typeLambdaBody}
```

#### wrapBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtermStep⟩⟨string⟩
    (λs:paths.SubtermStep. print.paths.subtermStep s)
    (print.paths.parseSubtermStep (print.paths.subtermStep paths.SubtermStep{wrapBody})))
expected: print.paths.subtermStep paths.SubtermStep{wrapBody}
```

### subtypeStep round-trip

#### annotatedBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{annotatedBody})))
expected: print.paths.subtypeStep paths.SubtypeStep{annotatedBody}
```

#### applicationArgument

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{applicationArgument})))
expected: print.paths.subtypeStep paths.SubtypeStep{applicationArgument}
```

#### applicationFunction

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{applicationFunction})))
expected: print.paths.subtypeStep paths.SubtypeStep{applicationFunction}
```

#### effectValue

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{effectValue})))
expected: print.paths.subtypeStep paths.SubtypeStep{effectValue}
```

#### eitherLeft

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{eitherLeft})))
expected: print.paths.subtypeStep paths.SubtypeStep{eitherLeft}
```

#### eitherRight

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{eitherRight})))
expected: print.paths.subtypeStep paths.SubtypeStep{eitherRight}
```

#### forallBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{forallBody})))
expected: print.paths.subtypeStep paths.SubtypeStep{forallBody}
```

#### functionCodomain

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{functionCodomain})))
expected: print.paths.subtypeStep paths.SubtypeStep{functionCodomain}
```

#### functionDomain

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{functionDomain})))
expected: print.paths.subtypeStep paths.SubtypeStep{functionDomain}
```

#### listElement

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{listElement})))
expected: print.paths.subtypeStep paths.SubtypeStep{listElement}
```

#### mapKeys

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{mapKeys})))
expected: print.paths.subtypeStep paths.SubtypeStep{mapKeys}
```

#### mapValues

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{mapValues})))
expected: print.paths.subtypeStep paths.SubtypeStep{mapValues}
```

#### optionalElement

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{optionalElement})))
expected: print.paths.subtypeStep paths.SubtypeStep{optionalElement}
```

#### pairFirst

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{pairFirst})))
expected: print.paths.subtypeStep paths.SubtypeStep{pairFirst}
```

#### pairSecond

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{pairSecond})))
expected: print.paths.subtypeStep paths.SubtypeStep{pairSecond}
```

#### recordField (named)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{recordField = model.Name{"field"}})))
expected: print.paths.subtypeStep paths.SubtypeStep{recordField = model.Name{"field"}}
```

#### setElement

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{setElement})))
expected: print.paths.subtypeStep paths.SubtypeStep{setElement}
```

#### unionField (named)

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{unionField = model.Name{"variant"}})))
expected: print.paths.subtypeStep paths.SubtypeStep{unionField = model.Name{"variant"}}
```

#### wrapBody

```
actual: optionals.withDefault⟨string⟩
  "<<parse failed>>"
  (optionals.map⟨paths.SubtypeStep⟩⟨string⟩
    (λs:paths.SubtypeStep. print.paths.subtypeStep s)
    (print.paths.parseSubtypeStep (print.paths.subtypeStep paths.SubtypeStep{wrapBody})))
expected: print.paths.subtypeStep paths.SubtypeStep{wrapBody}
```

### path erasure (TermGraph : TypeGraph)

#### listElement -> listElement

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{listElement = 0:int32}]}))
expected: "listElement"
```

#### setElement -> setElement

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{setElement = 0:int32}]}))
expected: "setElement"
```

#### optionalGiven -> optionalElement

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{optionalGiven}]}))
expected: "optionalElement"
```

#### injectField -> unionField (name preserved)

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{injectField = model.Name{"left"}}]}))
expected: "unionField:left"
```

#### recordField -> recordField (name preserved)

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{recordField = model.Name{"age"}}]}))
expected: "recordField:age"
```

#### mapEntry . pairFirst -> mapKeys

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath
      paths.SubtermPath{[paths.SubtermStep{mapEntry = 2:int32}, paths.SubtermStep{pairFirst}]}))
expected: "mapKeys"
```

#### mapEntry . pairSecond -> mapValues

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath
      paths.SubtermPath{[paths.SubtermStep{mapEntry = 2:int32}, paths.SubtermStep{pairSecond}]}))
expected: "mapValues"
```

#### nested: listElement . recordField -> listElement . recordField (name preserved)

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath
      paths.SubtermPath{[paths.SubtermStep{listElement = 0:int32}, paths.SubtermStep{recordField = model.Name{"x"}}]}))
expected: "listElement/recordField:x"
```

#### lambdaBody -> (none)

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{lambdaBody}]}))
expected: "<<no type-side position>>"
```

#### applicationFunction -> (none)

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{applicationFunction}]}))
expected: "<<no type-side position>>"
```

#### mapEntry (unprojected) -> (none)

```
actual: optionals.withDefault⟨string⟩
  "<<no type-side position>>"
  (optionals.map⟨paths.SubtypePath⟩⟨string⟩
    (λsp:paths.SubtypePath. print.paths.subtypePath sp)
    (validate.paths.eraseSubtermPath paths.SubtermPath{[paths.SubtermStep{mapEntry = 0:int32}]}))
expected: "<<no type-side position>>"
```

### synthesizeType on elaborated empty leaves

#### none<float64>

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{optional = none⟨model.Term⟩},
        type = model.Type{
          literal = model.LiteralType{
            float = model.FloatType{
              `float64`}}}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}}
```

#### []<string>

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{list = []⟨model.Term⟩},
        type = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{`string`}}}
```

#### empty set<int32>

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{set = sets.empty⟨model.Term⟩},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.model.type model.Type{set = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### empty map<string><int32>

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          typeApplication = model.TypeApplicationTerm{
            body = model.Term{
              map = maps.empty⟨model.Term⟩⟨model.Term⟩},
            type = model.Type{
              literal = model.LiteralType{
                `string`}}}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}
```

#### left(1)<int32><string>

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          typeApplication = model.TypeApplicationTerm{
            body = model.Term{
              either = (left model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩},
            type = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}},
        type = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      right = model.Type{literal = model.LiteralType{`string`}}}}
```

#### right(1.5)<string><float64>

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          typeApplication = model.TypeApplicationTerm{
            body = model.Term{
              either = (right model.Term{
                  literal = model.Literal{
                    float = model.FloatValue{
                      float64 = 1.5:float64}}})⟨model.Term⟩⟨model.Term⟩},
            type = model.Type{
              literal = model.LiteralType{
                `string`}}}},
        type = model.Type{
          literal = model.LiteralType{
            float = model.FloatType{
              `float64`}}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{literal = model.LiteralType{`string`}},
      right = model.Type{
        literal = model.LiteralType{
          float = model.FloatType{
            `float64`}}}}}
```

#### left(1)<r><int32> (no capture)

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{
          typeApplication = model.TypeApplicationTerm{
            body = model.Term{
              either = (left model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩},
            type = model.Type{
              variable = model.Name{"r"}}}},
        type = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{variable = model.Name{"r"}},
      right = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### bare none: its polymorphic type

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{optional = none⟨model.Term⟩})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"t"},
      body = model.Type{optional = model.Type{variable = model.Name{"t"}}}}}
```

#### partial map<string>: forall over the value type

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λty:model.Type. print.model.type ty)
  (subterms.synthesizeType⟨graph.Graph⟩⟨paths.SubtermPath⟩
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩ []⟨(model.Name, model.Term)⟩,
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩ []⟨(model.Name, model.TypeScheme)⟩,
      typeVariables = sets.empty⟨model.Name⟩}
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    model.Name{"x"}
    none⟨model.Type⟩
    paths.SubtermPath{[]⟨paths.SubtermStep⟩}
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩},
        type = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"v"},
      body = model.Type{
        map = model.MapType{
          keys = model.Type{
            literal = model.LiteralType{
              `string`}},
          values = model.Type{
            variable = model.Name{"v"}}}}}}
```

### graphToTermGraph on elaborated absent optionals

#### plain record, optional given

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨paths.TermGraph⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λ_:paths.TermGraph. "ok")
  (subterms.graphToTermGraph
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩
          [
            (
              model.Name{"x"},
              model.Term{
                record = model.Record{
                  typeName = model.Name{"example.Span"},
                  fields = [
                    model.Field{
                      name = model.Name{"start"},
                      term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                    model.Field{
                      name = model.Name{"end"},
                      term = model.Term{
                        optional = given model.Term{
                            literal = model.Literal{
                              float = model.FloatValue{
                                float64 = 2.0:float64}}}}}]}})⟨model.Name⟩⟨model.Term⟩],
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"x"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{variable = model.Name{"example.Span"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"example.Measurement"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"u"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                        model.FieldType{
                          name = model.Name{"value"},
                          type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                        model.FieldType{
                          name = model.Name{"error"},
                          type = model.Type{
                            optional = model.Type{
                              literal = model.LiteralType{
                                float = model.FloatType{
                                  `float64`}}}}}]}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.TimeUnit"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                    model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Duration"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  wrap = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"example.Measurement"}},
                      argument = model.Type{
                        variable = model.Name{"example.TimeUnit"}}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Offset"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{wrap = model.Type{variable = model.Name{"example.Duration"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Span"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"start"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                    model.FieldType{
                      name = model.Name{"end"},
                      type = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            float = model.FloatType{
                              `float64`}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      typeVariables = sets.empty⟨model.Name⟩})
expected: "ok"
```

#### plain record, optional none

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨paths.TermGraph⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λ_:paths.TermGraph. "ok")
  (subterms.graphToTermGraph
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩
          [
            (
              model.Name{"x"},
              model.Term{
                record = model.Record{
                  typeName = model.Name{"example.Span"},
                  fields = [
                    model.Field{
                      name = model.Name{"start"},
                      term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                    model.Field{
                      name = model.Name{"end"},
                      term = model.Term{
                        typeApplication = model.TypeApplicationTerm{
                          body = model.Term{
                            optional = none⟨model.Term⟩},
                          type = model.Type{
                            literal = model.LiteralType{
                              float = model.FloatType{
                                `float64`}}}}}}]}})⟨model.Name⟩⟨model.Term⟩],
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"x"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{variable = model.Name{"example.Span"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"example.Measurement"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"u"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                        model.FieldType{
                          name = model.Name{"value"},
                          type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                        model.FieldType{
                          name = model.Name{"error"},
                          type = model.Type{
                            optional = model.Type{
                              literal = model.LiteralType{
                                float = model.FloatType{
                                  `float64`}}}}}]}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.TimeUnit"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                    model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Duration"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  wrap = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"example.Measurement"}},
                      argument = model.Type{
                        variable = model.Name{"example.TimeUnit"}}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Offset"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{wrap = model.Type{variable = model.Name{"example.Duration"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Span"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"start"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                    model.FieldType{
                      name = model.Name{"end"},
                      type = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            float = model.FloatType{
                              `float64`}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      typeVariables = sets.empty⟨model.Name⟩})
expected: "ok"
```

#### parametric record, optional given

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨paths.TermGraph⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λ_:paths.TermGraph. "ok")
  (subterms.graphToTermGraph
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩
          [
            (
              model.Name{"x"},
              model.Term{
                wrap = model.WrappedTerm{
                  typeName = model.Name{"example.Offset"},
                  body = model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"example.Duration"},
                      body = model.Term{
                        typeApplication = model.TypeApplicationTerm{
                          body = model.Term{
                            record = model.Record{
                              typeName = model.Name{"example.Measurement"},
                              fields = [
                                model.Field{
                                  name = model.Name{"unit"},
                                  term = model.Term{
                                    inject = model.Injection{
                                      typeName = model.Name{"example.TimeUnit"},
                                      field = model.Field{
                                        name = model.Name{"second"},
                                        term = model.Term{`unit`}}}}},
                                model.Field{
                                  name = model.Name{"value"},
                                  term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                                model.Field{
                                  name = model.Name{"error"},
                                  term = model.Term{
                                    optional = given model.Term{
                                        literal = model.Literal{
                                          float = model.FloatValue{
                                            float64 = 0.1:float64}}}}}]}},
                          type = model.Type{
                            variable = model.Name{"example.TimeUnit"}}}}}}}})⟨model.Name⟩⟨model.Term⟩],
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"x"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{variable = model.Name{"example.Offset"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"example.Measurement"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"u"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                        model.FieldType{
                          name = model.Name{"value"},
                          type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                        model.FieldType{
                          name = model.Name{"error"},
                          type = model.Type{
                            optional = model.Type{
                              literal = model.LiteralType{
                                float = model.FloatType{
                                  `float64`}}}}}]}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.TimeUnit"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                    model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Duration"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  wrap = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"example.Measurement"}},
                      argument = model.Type{
                        variable = model.Name{"example.TimeUnit"}}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Offset"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{wrap = model.Type{variable = model.Name{"example.Duration"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Span"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"start"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                    model.FieldType{
                      name = model.Name{"end"},
                      type = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            float = model.FloatType{
                              `float64`}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      typeVariables = sets.empty⟨model.Name⟩})
expected: "ok"
```

#### parametric record, optional none

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨paths.TermGraph⟩⟨string⟩
  (λe:hydra.core.errors.Error. errors.error e)
  (λ_:paths.TermGraph. "ok")
  (subterms.graphToTermGraph
    graph.Graph{
      boundTerms = maps.fromList⟨model.Name⟩⟨model.Term⟩
          [
            (
              model.Name{"x"},
              model.Term{
                wrap = model.WrappedTerm{
                  typeName = model.Name{"example.Offset"},
                  body = model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"example.Duration"},
                      body = model.Term{
                        typeApplication = model.TypeApplicationTerm{
                          body = model.Term{
                            record = model.Record{
                              typeName = model.Name{"example.Measurement"},
                              fields = [
                                model.Field{
                                  name = model.Name{"unit"},
                                  term = model.Term{
                                    inject = model.Injection{
                                      typeName = model.Name{"example.TimeUnit"},
                                      field = model.Field{
                                        name = model.Name{"second"},
                                        term = model.Term{`unit`}}}}},
                                model.Field{
                                  name = model.Name{"value"},
                                  term = model.Term{literal = model.Literal{float = model.FloatValue{float64 = 1.5:float64}}}},
                                model.Field{
                                  name = model.Name{"error"},
                                  term = model.Term{
                                    typeApplication = model.TypeApplicationTerm{
                                      body = model.Term{
                                        optional = none⟨model.Term⟩},
                                      type = model.Type{
                                        literal = model.LiteralType{
                                          float = model.FloatType{
                                            `float64`}}}}}}]}},
                          type = model.Type{
                            variable = model.Name{"example.TimeUnit"}}}}}}}})⟨model.Name⟩⟨model.Term⟩],
      boundTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"x"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{variable = model.Name{"example.Offset"}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      classConstraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩,
      lambdaVariables = sets.empty⟨model.Name⟩,
      metadata = maps.empty⟨model.Name⟩⟨model.Term⟩,
      primitives = maps.empty⟨model.Name⟩⟨graph.Primitive⟩,
      schemaTypes = maps.fromList⟨model.Name⟩⟨model.TypeScheme⟩
          [
            (
              model.Name{"example.Measurement"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  forall = model.ForallType{
                    parameter = model.Name{"u"},
                    body = model.Type{
                      record = [
                        model.FieldType{name = model.Name{"unit"}, type = model.Type{variable = model.Name{"u"}}},
                        model.FieldType{
                          name = model.Name{"value"},
                          type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                        model.FieldType{
                          name = model.Name{"error"},
                          type = model.Type{
                            optional = model.Type{
                              literal = model.LiteralType{
                                float = model.FloatType{
                                  `float64`}}}}}]}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.TimeUnit"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  union = [
                    model.FieldType{name = model.Name{"millisecond"}, type = model.Type{`unit`}},
                    model.FieldType{name = model.Name{"second"}, type = model.Type{`unit`}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Duration"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  wrap = model.Type{
                    application = model.ApplicationType{
                      function = model.Type{
                        variable = model.Name{"example.Measurement"}},
                      argument = model.Type{
                        variable = model.Name{"example.TimeUnit"}}}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Offset"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{wrap = model.Type{variable = model.Name{"example.Duration"}}},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩,
            (
              model.Name{"example.Span"},
              model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"start"},
                      type = model.Type{literal = model.LiteralType{float = model.FloatType{`float64`}}}},
                    model.FieldType{
                      name = model.Name{"end"},
                      type = model.Type{
                        optional = model.Type{
                          literal = model.LiteralType{
                            float = model.FloatType{
                              `float64`}}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩})⟨model.Name⟩⟨model.TypeScheme⟩],
      typeVariables = sets.empty⟨model.Name⟩})
expected: "ok"
```
