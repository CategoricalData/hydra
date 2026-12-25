# Upgrading .hydra sources to a new Hydra version

Use this recipe when you have `.hydra` sources (or module JSON) written for one Hydra version and need them on a newer
one: typically when rebasing a branch across a release whose syntax or kernel types changed, as 0.18.1 to 0.18.2 did.

Reformatting with the new version alone does not work across such a change: the new parser can reject or reinterpret
the old text (newly reserved words, a doc-comment paragraph that changed meaning).
[`hydra-migrate`](../../overlay/python/hydra-build/src/main/python/hydra/build/overlay/python/migrate/README.md)
does the conversion through module JSON, with the old version reading the old text.
Its README covers the commands, the available migrations (0.18.1 to 0.18.2, 0.18.2 to 0.19.0) and their limitations; this recipe covers when and how to
apply it in a Hydra checkout.

## Prerequisites

- The source and target versions: the `currentVersion` in `hydra.json` before and after the change you are crossing.
- Python with `uv` available (the tool builds the source environment from PyPI).
- A target version that is published, or a source tree for it (`--to-path`).

## Steps

1. **Commit or stash your work first.**
   `--in-place` rewrites files; a clean tree makes the result reviewable with `git diff`.

2. **See what would change.**
   Run the tool with `--check` on the files or directories you own, using the versions from the prerequisites.
   It lists the files whose text changes.

3. **Migrate in place.**
   Run it again with `--in-place`.
   A file is rewritten only when the migrated text re-parses under the target version to the migrated module, so a
   failure leaves the original untouched and names the file.

4. **Review the diff.**
   Expect layout changes (the target's canonical printer reformats) besides the intended ones.
   Check the README's limitations for the version pair (for 0.18.1 to 0.18.2, trailing `# note` comments are dropped
   with a warning).

5. **Regenerate and verify.**
   Regenerate dist/json and the affected targets as for any source change
   (see [Generating code with Hydra](code-generation.md)), then run the tests for the packages you changed.

6. **For modules that still have a Haskell DSL twin,** migrating the `.hydra` text is not enough: edit the DSL twin
   and reprint the `.hydra` from it, so the two stay equal (`bin/verify-hydra-sources.sh` checks this).
   See [Textual sources](../build-system.md#textual-hydra-sources).

## When you make the breaking change yourself

Every breaking kernel change ships its own JSON migration in the same release;
see [Step 13: Ship a JSON migration](extending-hydra-core.md#step-13-ship-a-json-migration) and the
[Release policy][release-policy].

[release-policy]: https://github.com/CategoricalData/hydra/wiki/Release-policy#breaking-kernel-changes-ship-a-json-migration
