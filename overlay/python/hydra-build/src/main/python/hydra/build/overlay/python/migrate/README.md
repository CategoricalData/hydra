# hydra-migrate

Moves `.hydra` sources, and module JSON, from one Hydra version to another (#926).
Module JSON is the version-neutral interchange:

1. parse with the *source* version's parser and write its module JSON (`to_json.py`);
2. apply the chain of JSON migrations (`migrations.py`), one per breaking kernel change;
3. decode with the *target* version and print with its canonical printer (`from_json.py`).

Steps 1 and 3 run in separate environments (one process cannot load two versions of a package).
The source and, unless `--to-path` is given, the target environment are created with `uv` from PyPI.

```
python -m hydra.build.overlay.python.migrate.cli --from 0.18.1 --to 0.18.2 [--check | --in-place] FILE_OR_DIR...
python -m hydra.build.overlay.python.migrate.cli json --from V1 --to V2 IN.json OUT.json
```

Install with `pip install hydra-build`, which brings in the target version's `hydra-kernel`.
A console script is not generated: the wheel generator has no entry-point support, so the module form is the supported
invocation.

- Without a flag, a single file's migrated text goes to stdout.
- `--check` lists the files that would change.
- `--in-place` rewrites a file only when the migrated text re-parses, under the target, to the migrated module.
- `--from-python PYTHON` reuses an existing source environment; `--to-path PATH[:PATH]` runs the target from a
  source tree (for a version that is not yet published).

## 0.18.1 to 0.18.2

Migrations: `type-scheme-variables-to-forall` (a `type T = ∀a. …` header becomes the `Type.forall` chain 0.18.2
parses), `strip-source-spans` (0.18.1 JSON carries `sourceSpan` annotations that would leak into the reprint).
Reserved words get backticked, a second doc paragraph becomes `@comment`, and signature annotations are preserved
by the reprint itself.

Limitations:

- Full-line `#` comments are re-attached before the next definition. Trailing `code # note` comments are dropped,
  with a warning naming `file:line`.
- Formatting follows the target's canonical printer, so whitespace and layout change.
- Files that are already 0.18.2 are reported as errors (they are not valid 0.18.1).

## 0.18.2 to 0.19.0

Migration: `module-json-unchanged`. No kernel type that module JSON uses changed shape between the tags
(the kernel type definitions of every `dist/json` module were diffed), so the JSON step is the identity and the
chain exists to route through the two parsers.
The source-text changes are handled by the 0.19.0 parser and printer:

- `quote` is reserved: a definition or variable named `quote` is printed backticked.
- References are printed per reference (`lists.foldl`, with `import ... as lists`) instead of fully qualified.
- Operators print infix; the printed form of a module differs from 0.18.2's.
- Full-line `#` comments are carried by the tool (0.19.0's own parsers discard them); trailing `# note` comments
  are dropped with a warning, as in 0.18.1 to 0.18.2.

Not migrated mechanically, because they change the meaning of code that calls the kernel rather than the shape of
the module: a `.hydra` module that calls a kernel function whose signature changed in 0.19.0 must be edited by hand.
These are the functions that now return `either Error ...` (`lexical.resolveTerm`, `lexical.dereferenceSchemaType`,
`dependencies.replaceTypedefs`, the `checking.*EffectivelyEqual` family, `adapt.adapt*Type`,
`differentiation.differentiateTerm`/`differentiateFunction`/`differentiateBinary`/`gradient`), the printer functions
that take `PrintAliases` instead of a module-alias map, and the encoders that take a domain `Type`
(`encoding.encodeTypeNamed`, `encodeRecordTypeNamed`, `encodeWrappedTypeNamed`).
Definitions removed in 0.19.0 (the comment-preserving parser and `reformatModule`) have no replacement.
The totality rule (#908) is a validation change: recursive definitions it rejects need a rewrite or an exemption.

Fixtures: `fixtures/0.18.2-to-0.19.0/`.

## Validation on the 0.18.1 kernel

All 197 `.hydra` modules of the `0.18.1` tag (`packages/`, tests included) migrate to 0.18.2, and each migrated text
re-parses under 0.18.2 to the migrated module. Use `--jobs N` to run files in parallel (about 25 minutes at 4 jobs).
The comparison ignores `sourceSpan` annotations, imports the printer drops as unused, and the float32 literal
representation (0.18.1 JSON holds the widened double, 0.18.2 the shortest form).

## Tests

Fixtures are under `src/test/python/hydra/build/overlay/python/migrate/fixtures/`.
`check_fixtures.py FROM_PYTHON TO_PYTHONPATH fixtures/0.18.1-to-0.18.2` migrates each fixture, reparses the output
under the target, and compares the module with the migrated JSON.
