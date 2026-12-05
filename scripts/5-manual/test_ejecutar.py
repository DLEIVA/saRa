from pathlib import Path
from tempfile import TemporaryDirectory
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import ejecutar

sha256 = ejecutar.sha256


class CheckpointTests(unittest.TestCase):
    def test_resume_reuses_verified_pass_and_rejects_modified_artifact(self):
        def command(*args):
            if args[:2] == ("env", "LC_ALL=C"):
                return "Version: 2.7.27"
            if "diff" in args or "ls-files" in args:
                return ""
            return "revision"

        def stage(_evidence, inputs):
            (inputs / "historico").mkdir()

        completed = []
        fail = True

        def execute(block, folder, *_):
            completed.append(block)
            (folder / "capture.txt").write_text(block)
            if block == "5B" and fail:
                raise RuntimeError("interrupted")

        with TemporaryDirectory() as directory:
            output = Path(directory)
            args = SimpleNamespace(jmo=output / "test.jmo", modulo=output,
                                   idioma="es", preparar=False)
            with (patch.object(ejecutar, "command", side_effect=command),
                  patch.object(ejecutar, "sha256", side_effect=lambda path:
                               ejecutar.JMO_HASH if path == args.jmo else
                               sha256(path)),
                  patch.object(ejecutar, "module_identity", return_value={"build": ejecutar.COMMIT}),
                  patch.object(ejecutar, "stage_inputs", side_effect=stage),
                  patch.object(ejecutar, "execute", side_effect=execute),
                  patch.object(ejecutar.Path, "home", return_value=output)):
                self.assertEqual(ejecutar.run_local(args, output, output), 1)
                self.assertEqual(completed, ["5A", "5B"])
                self.assertIn("1 PASS · 1 FAIL · 3 pendientes",
                              (output / "RESUMEN.md").read_text())
                fail = False
                self.assertEqual(ejecutar.run_local(args, output, output), 0)
                self.assertEqual(completed, ["5A", "5B", "5B", "5C", "5D", "5E"])
                self.assertIn("5 PASS · 0 FAIL · 0 pendientes",
                              (output / "Dossier.html").read_text())
                capture, = output.glob("5A-*/capture.txt")
                capture.write_text("changed")
                with self.assertRaisesRegex(AssertionError, "Checkpoint alterado"):
                    ejecutar.run_local(args, output, output)


if __name__ == "__main__":
    unittest.main()
