"""Focused ZIP comparison tests, independent of jamovi."""

from pathlib import Path
import tempfile
import unittest
from zipfile import ZipFile, ZipInfo

from reproducibility import compare


class ReproducibilityTest(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.work = Path(temporary.name)
        self.first = self.work / "first.jmo"
        self.second = self.work / "second.jmo"
        self.record = {}
        self.files = {
            "jamovi.yaml": b"build-time: '2026-12-07T18:43:19.123Z'\nversion: '1.0.0'\n",
            "analysis.js": b"const result = 1;\n",
        }
        self.write(self.first, self.files)

    def write(self, path, files):
        with ZipFile(path, "w") as archive:
            for name, value in files.items():
                archive.writestr(ZipInfo("saRa/" + name), value)

    def compare(self, updates):
        self.write(self.second, self.files | updates)
        compare(self.first, self.second, self.work, self.record, self.unexpected_r)

    def unexpected_r(self, *_):
        self.fail("Unexpected R comparison")

    def test_equal_archive(self):
        self.compare({})
        self.assertEqual(self.record["binary"], "PASS")
        self.assertTrue(self.record["payload_identical"])

    def test_timestamp_only(self):
        self.compare({"jamovi.yaml": self.files["jamovi.yaml"].replace(b"43:19", b"43:36")})
        self.assertEqual(self.record["binary"], "FAIL")
        self.assertFalse(self.record["payload_identical"])
        self.assertEqual(set(self.record["changed"]), {"jamovi.yaml"})
        self.assertNotEqual(*self.record["archive_hashes"])

    def test_unexpected_code(self):
        with self.assertRaisesRegex(ValueError, "Unexpected file changes: analysis.js"):
            self.compare({"analysis.js": b"const result = 2;\n"})
        self.assertEqual(set(self.record["changed"]), {"analysis.js"})

    def test_unexpected_yaml_metadata(self):
        with self.assertRaisesRegex(ValueError, "changes outside the timestamp"):
            self.compare({"jamovi.yaml": self.files["jamovi.yaml"].replace(b"1.0.0", b"1.0.1")})

    def test_invalid_date(self):
        with self.assertRaises(ValueError):
            self.compare({"jamovi.yaml": self.files["jamovi.yaml"].replace(b"12-07", b"02-30")})

    def test_added_file(self):
        with self.assertRaisesRegex(ValueError, "inventories differ"):
            self.compare({"extra.js": b""})
        self.assertEqual(set(self.record["added"]), {"extra.js"})


if __name__ == "__main__":
    unittest.main()
