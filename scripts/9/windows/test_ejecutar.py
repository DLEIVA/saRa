import json
from pathlib import Path
import struct
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch
from zipfile import ZipFile

from ejecutar import Journal, digest, extract, inventory
from validar import REPAIR, repair_comparison


class WindowsTests(unittest.TestCase):
    def test_extract_keeps_dependency_cache_without_old_sara(self):
        with TemporaryDirectory() as work:
            folder = Path(work)
            seed = folder / "seed.jmo"
            with ZipFile(seed, "w") as archive:
                archive.writestr("saRa/R/lmom/DESCRIPTION", b"dependency")
                archive.writestr("saRa/R/saRa/DESCRIPTION", b"previous build")
            out = folder / "out"
            extract(seed, out, ("saRa", "R"), ("saRa", "R", "saRa"))
            self.assertEqual((out / "lmom/DESCRIPTION").read_bytes(), b"dependency")
            self.assertFalse((out / "saRa").exists())

    def test_extract_refuses_escape_and_case_collision(self):
        for names in (("../outside.dll",), ("R/one.dll", "R/ONE.dll"), ("R/COM1.dll",)):
            with self.subTest(names=names), TemporaryDirectory() as work:
                folder = Path(work)
                path = folder / "input.zip"
                with ZipFile(path, "w") as archive:
                    for name in names:
                        archive.writestr(name, b"")
                with self.assertRaises(RuntimeError):
                    extract(path, folder / "out")
                self.assertFalse((folder / "outside.dll").exists())

    def test_inventory_accepts_only_x64_pe_and_rejects_foreign_binaries(self):
        def pe(machine):
            header = bytearray(64)
            header[:2] = b"MZ"
            struct.pack_into("<I", header, 60, 64)
            return header + b"PE\0\0" + struct.pack("<H", machine)

        with TemporaryDirectory() as work:
            root = Path(work)
            for name, value in (("x64.dll", pe(0x8664)), ("arm.dll", pe(0xaa64)),
                                ("native.so", b"\x7fELF")):
                (root / name).write_bytes(value)
            self.assertEqual({row["file"]: row["status"] for row in inventory(root)},
                             {"x64.dll": "PASS", "arm.dll": "FAIL", "native.so": "FAIL"})

    def test_checkpoints_verify_sha_and_retry_only_failed_units(self):
        def record(out):
            (out / "example").write_bytes(b"evidence")

        def fail(_):
            raise RuntimeError("diagnosis")

        with TemporaryDirectory() as work:
            root = Path(work)
            journal = Journal(root, {"commit": "same"})
            checkpoint = journal.run("entorno", record)
            self.assertIsNone(journal.run("compilacion", fail))
            journal = Journal(root, {"commit": "same"})
            self.assertEqual(journal.run("entorno", fail), checkpoint)
            self.assertIsNotNone(journal.run("compilacion", record))
            report = json.loads((root / "RESUMEN.json").read_text())
            self.assertEqual(report["etapas"]["dependencias"]["status"], "PENDING")
            self.assertEqual(digest(checkpoint / "example"),
                             next(iter(report["etapas"]["entorno"]["artefactos"].values())))
            (checkpoint / "example").write_bytes(b"changed")
            self.assertIsNone(journal.run("entorno", record))
            self.assertEqual(journal.stages["entorno"]["status"], "FAIL")

    def test_repair_is_limited_to_named_wilcoxon_cells_and_notes(self):
        name = "Integral_CA_Windows.omv"
        prefix = (22, "saRa", "wilcoxT", "", 3, "cisMedps")
        value = REPAIR[name][0][0]
        cell = {"ubicacion": (*prefix, "cilMed[1]", 0),
                "original": ("number", "d", "nan"), "recalculado": ("number", "d", value)}
        note = {"ubicacion": (*prefix, "footnote", "cilMed[1]", 0),
                "original": ["DLL 'lmom' not found"],
                "recalculado": ["Nivell sol·licitat: 95%; nivell informat: 96.28%."]}
        with patch("validar.compare") as compare, TemporaryDirectory() as work:
            with self.assertRaises(ValueError):
                repair_comparison(name)({}, [], {}, [], Path(work))
        hooks = compare.call_args.kwargs
        self.assertTrue(hooks["cell_equivalence"](cell))
        self.assertFalse(hooks["cell_equivalence"]({**cell, "recalculado": ("number", "d", 3.0)}))
        self.assertFalse(hooks["cell_equivalence"]({**cell, "ubicacion": (*prefix, "other", 0)}))
        self.assertTrue(hooks["message_equivalence"](note))
        self.assertFalse(hooks["message_equivalence"](
            {**note, "recalculado": ["95% → 96.28%; DLL 'lmom' not found"]}))


if __name__ == "__main__":
    unittest.main()
