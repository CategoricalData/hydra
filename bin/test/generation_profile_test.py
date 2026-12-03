#!/usr/bin/env python3
"""Unit tests for bin/lib/generation_profile.py, the reference reader for package descriptors (#851).

Covers pattern matching, the three selectors, include/exclude precedence, the "include matches nothing" error,
absent families, and both module sources (scan with a test filter, and explicit lists).

Run:  python3 bin/test/generation_profile_test.py
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent.parent / "lib"))
import generation_profile as gp  # noqa: E402

MAIN = ["a.b.lib.one", "a.b.lib.two", "a.b.model", "a.b.terms", "a.b.util"]
TYPES = {"a.b.model", "a.b.util"}


class SelectTest(unittest.TestCase):
    def select(self, selection):
        return gp.select_modules(selection, MAIN, TYPES, "test")

    def test_matches(self):
        self.assertTrue(gp.matches("a.b.lib.*", "a.b.lib.one"))
        self.assertFalse(gp.matches("a.b.lib.*", "a.b.library"))
        self.assertTrue(gp.matches("a.b.model", "a.b.model"))
        self.assertFalse(gp.matches("a.b.model", "a.b.model.x"))

    def test_selectors(self):
        self.assertEqual(self.select({"select": "none"}), [])
        self.assertEqual(self.select({"select": "types"}), ["a.b.model", "a.b.util"])
        self.assertEqual(self.select({"select": "all"}), MAIN)

    def test_include_and_exclude(self):
        self.assertEqual(self.select({"select": "types", "include": ["a.b.lib.*"], "exclude": ["a.b.lib.two"]}),
                         ["a.b.lib.one", "a.b.model", "a.b.util"])
        self.assertEqual(self.select({"select": "none", "include": ["a.b.terms"]}), ["a.b.terms"])
        # exclude wins over include
        self.assertEqual(self.select({"select": "none", "include": ["a.b.terms"], "exclude": ["a.b.terms"]}), [])

    def test_include_matching_nothing_is_an_error(self):
        with self.assertRaises(gp.ProfileError):
            self.select({"select": "none", "include": ["a.b.missing"]})

    def test_bad_selector_is_an_error(self):
        with self.assertRaises(gp.ProfileError):
            self.select({"select": "some"})


class DescriptorTest(unittest.TestCase):
    def test_absent_families_select_nothing(self):
        desc = {"generation": {"dsl": {"select": "types"}}}
        fams = gp.evaluate_generation(Path("p"), desc, MAIN, TYPES)
        self.assertEqual(fams, {"dsl": ["a.b.model", "a.b.util"], "encode": [], "decode": []})

    def test_unknown_family_is_an_error(self):
        with self.assertRaises(gp.ProfileError):
            gp.evaluate_generation(Path("p"), {"generation": {"json": {"select": "all"}}}, MAIN, TYPES)

    def test_list_source(self):
        desc = {"modules": {"list": {"main": ["x.b", "x.a"], "test": ["x.t"]}}}
        self.assertEqual(gp.package_modules(Path("p"), desc), (["x.a", "x.b"], ["x.t"]))

    def test_no_modules_field(self):
        self.assertIsNone(gp.package_modules(Path("p"), {}))

    def test_scan_source_with_test_filter(self):
        with tempfile.TemporaryDirectory() as tmp:
            pkg = Path(tmp)
            for rel in ["x/core/model", "x/core/test/suite", "x/core/test/utils"]:
                path = pkg / "src" / "main" / "hydra" / (rel + ".hydra")
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text("")
            desc = {"modules": {"scan": {"test": {"include": ["x.core.test.*"], "exclude": ["x.core.test.utils"]}}}}
            self.assertEqual(gp.package_modules(pkg, desc), (["x.core.model", "x.core.test.utils"], ["x.core.test.suite"]))
            self.assertEqual(gp.package_modules(pkg, {"modules": {"scan": {}}}),
                             (["x.core.model", "x.core.test.suite", "x.core.test.utils"], []))

    def test_two_sources_is_an_error(self):
        with self.assertRaises(gp.ProfileError):
            gp.package_modules(Path("p"), {"modules": {"scan": {}, "list": {"main": [], "test": []}}})


if __name__ == "__main__":
    unittest.main()
