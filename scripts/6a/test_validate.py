from pathlib import Path
from tempfile import TemporaryDirectory
import unittest

import validate


class ContractTests(unittest.TestCase):
    def test_literal_labels_preserve_technical_schema(self):
        old = {"name": "spearmanR2", "type": "Bool", "default": False, "title": "R²"}
        validate.schema_contract(old, {**old, "title": "Squared Spearman's ρ"})
        with self.assertRaisesRegex(RuntimeError, "Schema value changed"):
            validate.schema_contract(old, {**old, "default": True})
        with self.assertRaisesRegex(RuntimeError, "Dynamic label changed"):
            validate.schema_contract({"title": "$key"}, {"title": "Fixed"})

    def test_read_native_compiled_options_without_executing_js(self):
        with TemporaryDirectory() as work:
            js = Path(work) / "compiled.js"
            js.write_text('const options = [{"name":"fstat","description":{"ui":"Help."}}];\n')
            self.assertEqual(validate.compiled_options(js)["fstat"]["description"]["ui"], "Help.")

    def test_approved_wording_is_independent_of_the_catalogue(self):
        key = "Geometric standard deviation"
        validate.check_terminology("es", {key: "Desviación estándar geométrica"})
        validate.check_terminology("ca", {key: "Desviació estàndard geomètrica"})
        with self.assertRaisesRegex(RuntimeError, "Desviación estándar geométrica"):
            validate.check_terminology("es", {key: "Desviación típica geométrica"})


class CheckpointTests(unittest.TestCase):
    def test_verified_attempt_is_reused_and_tampering_is_rejected(self):
        class FixtureValidation(validate.Validation):
            def units(self):
                yield "6A", "build", self.make_build

            def make_build(self, out):
                actions.append("build")
                (out / "build.log").write_text("ok")

        actions = []
        with TemporaryDirectory() as directory:
            root = Path(directory)
            output = root / "output"
            output.mkdir()
            for index in range(2):
                work = root / f"work-{index}"
                work.mkdir()
                FixtureValidation(root, output, work, None, "test", None).execute("6A")
            self.assertEqual(actions, ["build"])
            self.assertIn("Reutilizado", (output / "RESUMEN.md").read_text())
            build_log, = output.glob("build-*/build.log")
            build_log.write_text("changed")
            altered = root / "altered"
            altered.mkdir()
            with self.assertRaisesRegex(RuntimeError, "Checkpoint alterado"):
                FixtureValidation(root, output, altered, None, "test", None).execute("6A")


if __name__ == "__main__":
    unittest.main()
