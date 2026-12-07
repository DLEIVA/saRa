"""Regression tests for the linguistic audit checks."""

from pathlib import Path
import runpy
import unittest

audit = runpy.run_path(str(Path(__file__).with_name("validate_7_8.py")))


class CatalogueTests(unittest.TestCase):
    def test_reviewed_catalogues_match_inventory_and_glossary(self):
        _, coverage = audit["static_contracts"](audit["previous"].ROOT, audit["read_base"])
        self.assertEqual({locale: count["keys"] for locale, count in coverage.items()},
                         {"es": 593, "ca": 593})

    def test_protects_markup_placeholders_math_and_newlines(self):
        message = "<sub>H</sub> {value}% $key\nPr(X≤x)"
        audit["contract"](message, "<sub>H</sub> {value}% $key\nPr(X ≤ x)", "entry")
        for changed in (
            message.replace("</sub>", ""),
            message.replace("{value}", "{other}"),
            message.replace("$key", "$other"),
            message.replace("\n", " "),
            message.replace("≤", "<"),
        ):
            with self.subTest(changed=changed), self.assertRaises(RuntimeError):
                audit["contract"](message, changed, "entry")

    def test_rejects_duplicate_and_unsupported_po_entries(self):
        parse = audit["previous"].parse_po
        with self.assertRaisesRegex(RuntimeError, "Duplicate"):
            parse('msgid "entry"\nmsgstr "one"\nmsgid "entry"\nmsgstr "two"\n', "sample")
        with self.assertRaisesRegex(RuntimeError, "Unsupported"):
            parse('msgid "entry"\nmsgid_plural "entries"\nmsgstr[0] "one"\n', "sample")


if __name__ == "__main__":
    unittest.main()
