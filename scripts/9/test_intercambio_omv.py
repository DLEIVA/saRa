"""Regression checks for the OMV comparator and superiority reference."""

from types import SimpleNamespace
import struct
import unittest

from intercambio_omv import cells, superiority_reference


class Cell:
    def __init__(self, value):
        self.d = value

    def WhichOneof(self, _):
        return "d"


class Result:
    name = "test"
    table = SimpleNamespace(columns=[
        SimpleNamespace(name="stat", cells=[Cell(float("nan")), Cell(0.5)])
    ])

    def HasField(self, name):
        return name == "table"


class ExchangeTests(unittest.TestCase):
    def test_numeric_nan_has_a_stable_json_representation(self):
        self.assertEqual(list(cells(Result())), [
            (("test", "stat", 0), "nan"),
            (("test", "stat", 1), 0.5),
        ])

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
