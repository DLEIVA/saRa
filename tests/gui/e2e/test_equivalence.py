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
