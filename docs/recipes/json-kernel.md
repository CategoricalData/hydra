# Exporting and Verifying Hydra Modules as JSON

This recipe explains how to export Hydra modules to JSON and verify the export is consistent.

## Background

Hydra's kernel (types, modules, and test data) is defined in Haskell as the source of truth.
To make this data available to other implementations (Python, Java, etc.) without embedding Haskell-specific code,
the modules are exported to JSON format.

The JSON export provides a language-agnostic representation of:
- All kernel modules (types, terms, dependencies)
- Module metadata (name, descriptions)
- Type definitions and term bindings with inferred types

Type inference is performed on modules before export,
so the JSON files contain type-annotated terms (see [issue #253](https://github.com/CategoricalData/hydra/issues/253)).
This eliminates the need for downstream consumers to run inference themselves.

This supports [issue #243](https://github.com/CategoricalData/hydra/issues/243)
- enabling introspection and testing in non-Haskell implementations.

## Generated Files

JSON modules are exported per package under `dist/json/`.
The `update-json-main` executable fans out modules to per-package directories
based on the routing table in `Hydra.PackageRouting`.

**Kernel modules** (`dist/json/hydra-kernel/src/main/json/`):
```
dist/json/hydra-kernel/src/main/json/
├── hydra/
│   └── core/
│       ├── model.json      # Core types (terms, types, names)
│       ├── packaging.json  # Module and package type definitions
│       ├── graph.json      # Graph structures
│       └── ...
```

**Test modules** (`dist/json/hydra-kernel/src/test/json/`):
```
dist/json/hydra-kernel/src/test/json/
├── hydra/
│   └── core/
│       └── test/
│           ├── ...
```

**Per-package modules** (e.g. `dist/json/hydra-java/src/main/json/`):
Each package gets its own directory with a `manifest.json` listing its modules.
Current packages: `hydra-kernel`, `hydra-build`, `hydra-haskell`, `hydra-jvm`, `hydra-java`,
`hydra-python`, `hydra-scala`, `hydra-typescript`, `hydra-lisp`, `hydra-pg`, `hydra-rdf`,
`hydra-bench` (opt-in).
The `dist/json/` tree also carries the head-bud and extension trees (`hydra-rocq`, `hydra-go`,
`hydra-wasm`, `hydra-ext`).

Each file contains a single module encoded as JSON, using Hydra's type-directed JSON encoding.

## Quick Commands

### Export kernel modules to JSON

```bash
cd heads/haskell
./bin/update-json-kernel.sh
```

`update-json-kernel` does not yet write byte-identical output to `update-json-main`, the canonical Phase 1 writer:
it infers a different form of `printRegex`'s type in four `print` regex modules
([#875](https://github.com/CategoricalData/hydra/issues/875)).
After running it, restore those files as described in
[troubleshooting](../troubleshooting.md#verify-hydra-sourcessh-reports-a-difference).

### Export all packages to JSON

```bash
cd heads/haskell
./bin/update-json-main.sh
```

This exports kernel, coder, PG, and RDF modules to their per-package directories.

### Export test modules to JSON

```bash
cd heads/haskell
./bin/update-json-test.sh
```

### Verify JSON consistency (kernel)

```bash
cd heads/haskell
./bin/verify-json-kernel.sh
```

All scripts build the necessary executables automatically.

## When to Run

### Update JSON

- **update-json-kernel**: Run after changes to kernel type definitions (`Hydra.Sources.*`), module structure,
  or term encodings
- **update-json-main**: Run after changes to any main modules (kernel + coders + PG + RDF)
- **update-json-test**: Run after changes to test modules (`Hydra.Sources.Test.*`)

### Verify JSON (verify-json-kernel)

Run to confirm:
- JSON files are valid and parseable
- Decoded modules match original sources exactly
- JSON encoding/decoding is lossless

This is especially useful after:
- Changes to JSON encoding (`Hydra.Core.Json.Encode`)
- Changes to JSON decoding (`Hydra.Core.Json.Decode`)
- Changes to module encoding (`Hydra.Core.Encode.Packaging`)
- Upgrading dependencies that affect serialization

## Manual Steps

### Building executables

```bash
cd heads/haskell
stack build hydra:update-json-kernel hydra:update-json-main hydra:update-json-test hydra:verify-json-kernel
```

### Running update (kernel)

```bash
stack exec update-json-kernel
```

### Running update (main)

```bash
stack exec update-json-main
```

### Running update (test)

```bash
stack exec update-json-test
```

### Running verification

```bash
stack exec verify-json-kernel
```

Output (success):
```
=== SUCCESS ===
All 118 modules verified successfully!
```

Output (failure):
```
=== FAILED ===
3 modules failed verification:
  hydra.core.model: element count differs: 42 vs 41
  hydra.core.packaging: type differs for moduleName
  ...
```

## How Verification Works

The verification process:

1. **Builds a graph** from all kernel modules to provide type information
2. **Creates a schema map** mapping type names to their definitions
3. **For each module**:
   - Reads the JSON file from `dist/json/hydra-kernel/src/main/json/`
   - Parses JSON using Aeson (fast native parser)
   - Decodes JSON to a Hydra Term using type-directed decoding
   - Decodes the Term to a Module structure
   - Compares with the original source module

Type-directed decoding uses the schema map to resolve type references (`TypeVariable`)
and handle wrapped types (`TypeWrap`).

## Troubleshooting

### "file not found" errors

Ensure JSON files exist by running `update-json-kernel` first:
```bash
./bin/update-json-kernel.sh
./bin/verify-json-kernel.sh
```

### "unknown type variable" errors

The JSON decoder couldn't resolve a type reference. This indicates:
- A missing type in the schema map
- A type that wasn't exported to JSON
- A mismatch between source and JSON

Check that the referenced type exists in `kernelModules`.

### "unknown wrapped type" errors

Similar to type variable errors, but for newtype/wrapped types.
Ensure the wrapped type's definition is included in the kernel modules.

### "content mismatch" errors

The decoded module differs from the original. The error message indicates:
- Which field differs (name, elements, dependencies, description)
- For element differences, which binding differs (name, type, or term)

Debug by:
1. Examining the specific JSON file
2. Checking recent changes to the module source
3. Comparing field by field using the verification output

### Verification is slow

Verification builds the full module graph and schema, which takes time. This is expected for 100+ modules.
The tool uses Aeson for fast JSON parsing to minimize overhead.

## Architecture

### Key files

| File | Purpose |
|------|---------|
| `heads/haskell/src/exec/update-json-kernel/Main.hs` | Executable to generate kernel module JSON files |
| `heads/haskell/src/exec/update-json-main/Main.hs` | Executable to generate per-package JSON files |
| `heads/haskell/src/exec/update-json-test/Main.hs` | Executable to generate test module JSON files |
| `heads/haskell/src/exec/verify-json-kernel/Main.hs` | Executable to verify JSON consistency |
| `heads/haskell/bin/update-json-kernel.sh` | Wrapper script for kernel generation |
| `heads/haskell/bin/update-json-main.sh` | Wrapper script for main generation |
| `heads/haskell/bin/update-json-test.sh` | Wrapper script for test generation |
| `heads/haskell/bin/verify-json-kernel.sh` | Wrapper script for verification |
| `dist/json/hydra-kernel/src/main/json/` | Generated JSON output (kernel) |
| `dist/json/hydra-kernel/src/test/json/` | Generated JSON output (test) |
| `dist/json/hydra-<pkg>/src/main/json/` | Generated JSON output (per-package: coders, PG, RDF) |

### Dependencies

- **update-json-kernel/main/test**: Uses `Hydra.Generation.writeModulesJson` with type inference
  and schema map for type-directed encoding
- **verify-json-kernel**: Uses `Hydra.Core.Json.Decode.fromJson` with type-directed decoding

### JSON encoding format

Modules are encoded using Hydra's type-directed JSON format:
- Records omit type names (inferred from schema)
- Unions use single-key objects (`{"variant": value}`)
- Wrapped types encode the inner value directly
- Maps use `[{"@key": k, "@value": v}, ...]` format
- Simple optionals (`optional<T>` where `T` is not itself optional): `null` for none,
  plain value for given.
  In records, none fields are omitted entirely.
- Nested optionals (`optional<optional<T>>`): `null` for none, `[value]` for given
  (array-wrapped for round-trip fidelity)

## Related Documentation

- [Synchronizing Hydra-Python](syncing-python.md) - Related workflow for Python artifacts
- [Creating a new Hydra implementation](new-implementation.md) - Using JSON kernel in new implementations
- [GitHub Issue #243](https://github.com/CategoricalData/hydra/issues/243) - Original feature request
