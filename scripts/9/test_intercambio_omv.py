"""Regression checks for the OMV comparator and superiority reference."""

from types import SimpleNamespace
import json
from pathlib import Path
import struct
from tempfile import TemporaryDirectory
import unittest
from zipfile import ZipFile

from intercambio_omv import (CASES, cells, equivalent_cell, run_cases,
                             superiority_reference, write_probe_input)


class Cell:
    def __init__(self, value):
        self.d = value

    def WhichOneof(self, _):
        return "d"


class Result:
    name = "test"
    table = SimpleNamespace(columns=[
        SimpleNamespace(name="stat", type="number", cells=[Cell(float("nan")), Cell(0.5)])
    ])

    def HasField(self, name):
        return name == "table"


class ExchangeTests(unittest.TestCase):
    def test_numeric_nan_has_a_stable_json_representation(self):
        self.assertEqual(list(cells(Result())), [
            (("test", "stat", 0), "number", "d", "nan"),
            (("test", "stat", 1), "number", "d", 0.5),
        ])

    def test_tolerance_is_restricted_to_finite_real_results(self):
        self.assertTrue(equivalent_cell(("number", "d", 1.0), ("number", "d", 1.0 + 1e-15)))
        self.assertTrue(equivalent_cell(("number", "d", 0.0), ("number", "d", 1e-15)))
        self.assertFalse(equivalent_cell(("number", "d", 1.0), ("number", "d", 1.0 + 1e-12)))
        self.assertFalse(equivalent_cell(("integer", "d", 1.0), ("integer", "d", 1.0 + 1e-15)))
        self.assertFalse(equivalent_cell(("number", "d", "nan"), ("number", "d", 1.0)))
        self.assertFalse(equivalent_cell(("number", "o", 1), ("number", "d", 1.0)))

    def test_batch_continues_after_failure_and_preserves_pending(self):
        fail, passed, pending = sorted(CASES)[:3]

        def execute(name, attempt):
            (attempt / name.replace("_Windows", "_Retorno_Linux")).write_bytes(b"evidencia")
            return {"intercambio": {"status": "FAIL" if name == fail else "PASS"},
                    "superioridad": {"status": "PASS"}}

        with TemporaryDirectory() as work:
            output = Path(work)
            self.assertEqual(run_cases((fail, passed), output, {}, execute), 1)
            result = json.loads((output / "RESUMEN.json").read_text())
            self.assertEqual(result[fail]["clasificacion_copia"], "diagnostico")
            self.assertEqual(result[fail]["comprobaciones"]["superioridad"]["status"], "PASS")
            self.assertEqual(result[passed]["clasificacion_copia"], "retorno")
            self.assertEqual(result[pending]["status"], "PENDING")
            self.assertEqual(run_cases((passed,), output, {}, execute), 1)

    def test_probe_preserves_data_members_and_omits_saved_results(self):
        data = {"data.bin": b"data", "metadata.json": b'{"weights":"Weight"}',
                "meta": b"header", "xdata.json": b"levels", "strings.bin": b"strings"}
        with TemporaryDirectory() as work:
            original, probe = (Path(work) / f"{name}.omv" for name in ("original", "probe"))
            with ZipFile(original, "w") as archive:
                for name, value in data.items():
                    archive.writestr(name, value)
                archive.writestr("01 wilcoxT/analysis", b"saved")
            write_probe_input(original, probe)
            with ZipFile(probe) as archive:
                self.assertEqual({name: archive.read(name) for name in archive.namelist()}, data)
            with ZipFile(original) as archive:
                self.assertEqual(archive.read("01 wilcoxT/analysis"), b"saved")

    def test_superiority_uses_levels_filter_frequency_weights_and_missing_values(self):
        fields = [
            {"name": name, "dataType": kind,
             "columnType": "Filter" if name == "keep" else "Data", "active": True}
            for name, kind in [("X", "Decimal"), ("Y", "Decimal"), ("Grupo", "Text"),
                               ("keep", "Integer"), ("weight", "Integer")]
        ]
        data = {
            "metadata": {"dataSet": {"fields": fields, "rowCount": 5, "weights": "weight"}},
            "levels": {"Grupo": {"labels": [[2, "B"], [1, "A"]]}},
            "binary": {"data.bin": struct.pack(
                "<10d15i", 1, 2, 1, 10, float("nan"), 4, 3, 5, 1, 6,
                2, 2, 1, 1, 2, 1, 1, 1, 0, 1, 2, 1, 1, 1, 1)},
        }
        self.assertEqual(superiority_reference(data), {"X": 2 / 3, "Y": 1 / 4})


if __name__ == "__main__":
    unittest.main()
