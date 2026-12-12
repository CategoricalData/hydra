<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.hashing

Generated from the kernel test module `hydra.core.test.lib.hashing` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/hashing.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.hashing as hashing
import hydra.core.lib.literals as literals
import hydra.core.lib.text as text
import hydra.core.model as model
import hydra.core.testing as testing
```

## hydra.core.lib.hashing primitives

### matchesKnownAnswerVectors

#### empty input

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256.matchesKnownAnswerVectors"}`

```
actual: (λs:string. s) (literals.binaryToBase64 (hashing.sha256 (text.encodeUtf8 "")))
expected: (λs:string. s) "47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU="
```

#### abc

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256.matchesKnownAnswerVectors"}`

```
actual: (λs:string. s) (literals.binaryToBase64 (hashing.sha256 (text.encodeUtf8 "abc")))
expected: (λs:string. s) "ungWv48Bz+pBQUDeXa4iI7ADYaOWF3qctBD/YfIAFa0="
```

### sha256Hex

#### matchesKnownAnswerVectors

##### empty input

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256Hex.matchesKnownAnswerVectors"}`

```
actual: (λs:string. s) (hashing.sha256Hex (text.encodeUtf8 ""))
expected: (λs:string. s) "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
```

##### abc

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256Hex.matchesKnownAnswerVectors"}`

```
actual: (λs:string. s) (hashing.sha256Hex (text.encodeUtf8 "abc"))
expected: (λs:string. s) "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
```

##### multi-block input (spans two SHA-256 blocks)

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256Hex.matchesKnownAnswerVectors"}`

```
actual: (λs:string. s)
  (hashing.sha256Hex
    (text.encodeUtf8 "The quick brown fox jumps over the lazy dog. Pack my box with five dozen liquor jugs."))
expected: (λs:string. s) "d51712a8d1852b5acf942c19caddf168f80120d2f3a72c2d917227fd37f22788"
```

#### handlesPaddingBoundariesCorrectly

##### padding boundary: 55 bytes (fills one block)

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256Hex.handlesPaddingBoundariesCorrectly"}`

```
actual: (λs:string. s) (hashing.sha256Hex (text.encodeUtf8 "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))
expected: (λs:string. s) "9f4390f8d30c2dd92ec9f095b65e2b9ae9b0a925a5258e241c9f1e910f734318"
```

##### padding boundary: 56 bytes (forces a second block)

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256Hex.handlesPaddingBoundariesCorrectly"}`

```
actual: (λs:string. s) (hashing.sha256Hex (text.encodeUtf8 "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))
expected: (λs:string. s) "b35439a4ac6f0948b6d6f9e3c6af0f5f590ce20f1bde7090ef7970686ec6738a"
```

##### padding boundary: 63 bytes (one below block size)

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256Hex.handlesPaddingBoundariesCorrectly"}`

```
actual: (λs:string. s) (hashing.sha256Hex (text.encodeUtf8 "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))
expected: (λs:string. s) "7d3e74a05d7db15bce4ad9ec0658ea98e3f06eeecf16b4c6fff2da457ddc2f34"
```

##### padding boundary: 64 bytes (exactly one block)

**Provisions**: `model.Name{"hydra.core.lib.hashing.sha256Hex.handlesPaddingBoundariesCorrectly"}`

```
actual: (λs:string. s)
  (hashing.sha256Hex (text.encodeUtf8 "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))
expected: (λs:string. s) "ffe054fe7ae0cb6dc65c3af9b61d5209f439851db43d0ba5997337df154668eb"
```
