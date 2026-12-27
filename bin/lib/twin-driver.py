#!/usr/bin/env python3
"""Write a Haskell driver (for `ghc -e main`) that compares .hydra kernel modules with their DSL twins (#1069).

It reproduces the "has structurally equal modules" check of heads/haskell/src/test/haskell/Hydra/LoadedUniverseSpec.hs
for the given modules only: the .hydra sources of the modules and of everything they import (hydra-kernel imports nothing
else) are parsed together with the generated parser, then each module's `show` is compared with that of its twin after
alignDependencies, definition by definition. A module without a twin is skipped (a .hydra-only module).

Usage: twin-driver.py --tree <worktree> --out Driver.hs FILE.hydra...
Prints "twins: N" (the modules that have one) so the caller can skip the run when there are none.
"""
import argparse
import os
import re
import sys

MODULE_RE = re.compile(r"^module (\S+)", re.M)
IMPORT_RE = re.compile(r"^import (\S+)", re.M)


def kernel_sources(tree):
    """module name -> .hydra path, for every hydra-kernel source."""
    root = os.path.join(tree, "packages", "hydra-kernel", "src", "main", "hydra")
    found = {}
    for dirpath, _, names in os.walk(root):
        for n in names:
            if n.endswith(".hydra"):
                f = os.path.join(dirpath, n)
                m = MODULE_RE.search(open(f, encoding="utf-8").read())
                if m:
                    found[m.group(1)] = f
    return found


def twin_modules(tree):
    """module name -> Haskell module name of its DSL twin (a file defining `ns = ModuleName "<name>"`)."""
    root = os.path.join(tree, "packages", "hydra-kernel", "src", "main", "haskell")
    found = {}
    pat = re.compile(r'^ns\s*=\s*ModuleName\s+"([^"]+)"', re.M)
    for dirpath, _, names in os.walk(root):
        for n in names:
            if n.endswith(".hs"):
                f = os.path.join(dirpath, n)
                text = open(f, encoding="utf-8").read()
                m = pat.search(text)
                hm = re.search(r"^module (\S+)", text, re.M)
                if m and hm and re.search(r"^module_\s*::\s*Module", text, re.M):
                    found[m.group(1)] = hm.group(1)
    return found


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--tree", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("files", nargs="+")
    args = ap.parse_args()
    sources = kernel_sources(args.tree)
    twins = twin_modules(args.tree)
    targets = []
    for f in args.files:
        m = MODULE_RE.search(open(f, encoding="utf-8").read())
        if m and m.group(1) in twins and sources.get(m.group(1)) == os.path.abspath(f):
            targets.append(m.group(1))
    # import closure within the kernel
    closure, todo = {}, list(targets)
    while todo:
        n = todo.pop()
        if n in closure or n not in sources:
            continue
        closure[n] = sources[n]
        todo.extend(IMPORT_RE.findall(open(sources[n], encoding="utf-8").read()))
    imports = "\n".join(f"import qualified {twins[n]} as T{i}" for i, n in enumerate(targets))
    entries = ",\n    ".join(f'("{n}", T{i}.module_)' for i, n in enumerate(targets))
    files = ",\n    ".join(f'"{closure[n]}"' for n in sorted(closure))
    driver = f'''module Main where

import Hydra.Kernel
import Hydra.Core.Packaging
import qualified Hydra.Core.Parse.Packaging as ParsePackaging
import Hydra.Sources.Kernel.AlignDependencies (alignDependencies)
import qualified Data.List as L
import qualified Data.Map as M
{imports}

-- The .hydra sources of the target modules and of everything they import.
sourceFiles :: [FilePath]
sourceFiles = [
    {files}]

-- (module name, its DSL twin)
twins :: [(String, Module)]
twins = [
    {entries}]

definitionNameOf :: Definition -> String
definitionNameOf d = case d of
  DefinitionTerm td -> unName (termDefinitionName td)
  DefinitionType td -> unName (typeDefinitionName td)
  DefinitionPrimitive pd -> unName (primitiveDefinitionName pd)

-- The first position where two strings differ, with some context around it.
firstDifference :: String -> String -> String
firstDifference a b = "at character " ++ show n ++ ":\\n    .hydra: ..." ++ ctx a ++ "...\\n    twin  : ..." ++ ctx b ++ "..."
  where
    n = length (takeWhile id (zipWith (==) a b))
    ctx s = take 160 (drop (max 0 (n - 60)) s)

main :: IO ()
main = do
  sources <- mapM (\\f -> (,) f <$> readFile f) sourceFiles
  loaded <- case ParsePackaging.parseModules [] sources of
    Left err -> fail ("TWIN: cannot parse the .hydra sources: " ++ err)
    Right ms -> return ms
  let byName = M.fromList [(unModuleName (moduleName m), m) | m <- loaded]
  mapM_ (compareOne byName) twins

compareOne :: M.Map String Module -> (String, Module) -> IO ()
compareOne byName (name, twin0) = case M.lookup name byName of
  Nothing -> putStrLn ("TWIN: " ++ name ++ ": not loaded from its .hydra file")
  Just m -> do
    let twin = alignDependencies twin0
        mNames = map definitionNameOf (moduleDefinitions m)
        tNames = map definitionNameOf (moduleDefinitions twin)
        defsDiffer = [ (definitionNameOf d, d, t) | (d, t) <- zip (moduleDefinitions m) (moduleDefinitions twin),
                       definitionNameOf d == definitionNameOf t, show d /= show t ]
        header x = (moduleDependencies x, moduleMetadata x)
    if show m == show twin
      then putStrLn ("TWIN: " ++ name ++ ": equal to its DSL twin")
      else do
        if mNames /= tNames
          then putStrLn ("TWIN: " ++ name ++ ": definitions differ in names or order: .hydra-only "
                 ++ show (mNames L.\\\\ tNames) ++ ", twin-only " ++ show (tNames L.\\\\ mNames))
          else return ()
        mapM_ (\\(n, d, t) -> putStrLn ("TWIN: " ++ name ++ ": definition " ++ n ++ " differs " ++ firstDifference (show d) (show t)))
              (take 20 defsDiffer)
        if show (header m) /= show (header twin)
          then putStrLn ("TWIN: " ++ name ++ ": dependencies or metadata differ " ++ firstDifference (show (header m)) (show (header twin)))
          else return ()
'''
    open(args.out, "w", encoding="utf-8").write(driver)
    print(f"twins: {len(targets)}")


if __name__ == "__main__":
    main()
