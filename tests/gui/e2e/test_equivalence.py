"""Regression checks for deterministic fixtures and visual comparisons."""

import errno
from pathlib import Path
import shutil
import tempfile
import unittest
from unittest.mock import patch
from zipfile import ZipFile

from PIL import Image

from desktop import temporary_profile
from equivalence import visual_difference
from omv import make_fixture, read_fixture
from ordinal import association_reference
from scenarios import COLUMNS, PAIRS, ROWS


class FixtureTests(unittest.TestCase):
    def test_omv_reproducibility_and_declared_unused_levels(self):
        with tempfile.TemporaryDirectory() as directory:
            first = Path(directory) / "first.omv"
            second = Path(directory) / "second.omv"
            make_fixture(first, "ca")
            make_fixture(second, "ca")
            self.assertEqual(first.read_bytes(), second.read_bytes())
            with ZipFile(first) as archive:
                self.assertTrue(all(info.date_time == (1980, 1, 1, 0, 0, 0)
                                    for info in archive.infolist()))
            metadata = read_fixture(first)
        self.assertEqual(metadata["locale"], "ca")
        self.assertEqual(metadata["rows"], 8)
        self.assertEqual([field["measure"] for field in metadata["fields"]],
                         ["Nominal", "Nominal", "Ordinal", "Ordinal"])
        self.assertEqual(metadata["fields"][2]["levels"][-1],
                         [3, "UnusedRow", "3", True, False, False])
        self.assertNotIn(3, metadata["values"][16:24])
        self.assertEqual(metadata["values"][23], -2147483648)


    def test_ordinal_constant_is_declared_and_complete(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "ordinal.omv"
            make_fixture(path, "es", constant=True)
            data = read_fixture(path)
        field = data["fields"][-1]
        self.assertEqual((field["name"], field["measure"]), ("OrdConstant", "Ordinal"))
        self.assertEqual(field["levels"], [[1, "Constant", "1", True, False, False]])
        self.assertEqual(data["values"][-8:], [1] * 8)


class OrdinalReferenceTests(unittest.TestCase):
    def test_ties_missing_levels_and_constant(self):
        counts, indices = association_reference(PAIRS, ROWS, COLUMNS)
        self.assertEqual(counts, (6, 1, 9, 9, 4))
        self.assertEqual(indices, (5/7, 5/21, 5/12, 15/49, 5/12, 5/12, 5/12, 5/17))
        constant = [(row, "Constant") for row, _ in PAIRS]
        counts, indices = association_reference(constant, ROWS, ["Constant"])
        self.assertEqual(counts, (0, 0, 9, 21, 9))
        self.assertEqual(indices, (None, 0, None, None, None, 0, 0, 0))
        swapped = [(col, row) for row, col in constant]
        _, indices = association_reference(swapped, ["Constant"], ROWS)
        self.assertEqual(indices, (None, 0, None, None, 0, None, 0, 0))


class ProfileTests(unittest.TestCase):
    def test_cleanup_retries_concurrent_shutdown_write(self):
        remove = shutil.rmtree
        attempts = 0

        def concurrent_write(path):
            nonlocal attempts
            attempts += 1
            if attempts == 1:
                raise OSError(errno.ENOTEMPTY, "simulated late settings write")
            remove(path)

        with patch("desktop.shutil.rmtree", side_effect=concurrent_write):
            with temporary_profile() as profile:
                self.assertTrue(profile.is_dir())
        self.assertEqual(attempts, 2)
        self.assertFalse(profile.exists())


class PixelTests(unittest.TestCase):
    def test_pixel_difference_classifies_low_amplitude_and_changes(self):
        with tempfile.TemporaryDirectory() as directory:
            a, b, delta = [Path(directory) / f"{stem}.png" for stem in ("a", "b", "delta")]
            image = Image.new("RGB", (4, 4))
            image.save(a)
            def compare():
                image.save(b)
                return visual_difference(a, b, delta)
            self.assertEqual(compare()["status"], "pixel_identical")
            image.putpixel((1, 1), (2, 0, 0))
            self.assertEqual(compare()["status"], "low_amplitude_only")
            image.putpixel((2, 2), (0, 0, 3))
            result = compare()
            self.assertEqual(result["status"], "pixel_difference_for_review")
            self.assertEqual(result["changed_pixels"], 2)
            self.assertEqual(result["pixels_delta_over_2"], 1)
            self.assertTrue(delta.is_file())


if __name__ == "__main__":
    unittest.main()
