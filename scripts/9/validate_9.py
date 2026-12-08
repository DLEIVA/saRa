"""Coordinate the existing saRa audit checks against the fixed phase 9 candidate."""

import hashlib
import json
from functools import partial
from pathlib import Path
import runpy
import shutil
import signal
import sys

from reproducibility import compare

HERE = Path(__file__).resolve().parent
linguistic = runpy.run_path(str(HERE.parent / "7-8/validate_7_8.py"))
previous = linguistic["previous"]
six_c = linguistic["six_c"]
six_b = six_c["six_b"]
phase5 = previous.PHASE5

PRODUCT = "8fd469fa75c75227f9406da2c5e6077bf6fdbcb8"
REFERENCE = linguistic["REFERENCE"]
ARCHIVES = ("evidencia-5D.2.zip", "evidencia-5E.2.zip",
            "evidencia-5E.2-compatibilidad.zip")
SUITE_PATH = Path("tests/testthat")
SUITE_UPDATES = {str(SUITE_PATH / f"test-{name}.R") for name in (
    "5a-contingency-tables", "audit-statistics", "translation-output",
)}
DEPENDENCIES = r'''
d <- read.dcf("DESCRIPTION")
packages <- trimws(gsub("\\s*\\(.*?\\)", "", strsplit(d[1,"Imports"], ",")[[1]],
                       perl=TRUE))
cat(R.version.string, "\\n")
for (p in c(packages, "testthat", "pkgload"))
    cat(p, as.character(packageVersion(p)), "\\n")
'''


class Validation(linguistic["Validation"]):
    def numeric(self, out):
        distributions = out / "distribuciones-y-tablas"
        states = out / "estados"
        distributions.mkdir()
        states.mkdir()
        super().numeric(distributions)
        six_c["Validation"].numeric(self, states)

    def source_contracts(self, out):
        super().source_contracts(out)
        changed_tests = set(previous.git("diff", "--name-only", PRODUCT, self.head, "--",
                                         "tests").splitlines())
        previous.require(changed_tests <= SUITE_UPDATES, "Unexpected test changes")
        previous.require(not previous.git("diff", "--name-only", PRODUCT, self.head, "--",
                                          "docs/development/PHASE_7_8_INVENTORY.json",
                                          "scripts/6a/terminology.json", "scripts/7-8/terminology.json"),
                         "Approved linguistic inputs differ from the fixed candidate")
        (out / "source-tree.txt").write_text(previous.git("ls-tree", "-r", PRODUCT) + "\n")

    def runtime(self, out):
        bootstrap = (self.extract(ARCHIVES[-1]) / "native-bootstrap.R").read_text()
        self.cmd(["Rscript", "--vanilla", "-e", DEPENDENCIES +
                  'cat("jmvtools", as.character(packageVersion("jmvtools")), "\\n")'],
                 out / "local.log")
        self.cmd([*self.native(), "-e", bootstrap + "\n" + DEPENDENCIES], out / "integrado.log")
        self.cmd([self.node(), "--version"], out / "node.log")
        self.cmd([self.node(), previous.ROOT / "tests/gui/frequency-selectors.cjs"],
                 out / "frequency-selectors.log")
        self.cmd(["flatpak", "info", previous.APP], out / "flatpak.log")
        self.cmd([*phase5["FLATPAK"], "--command=jamovi", previous.APP, "--version"],
                 out / "jamovi.log")

    def build(self, out):
        super().build(out)
        relative = "native/source/build/R4.5.0-x64-linux/saRa"
        previous.json_record(out / "ruta-build.json", {"installation": str(self.work / relative)})

    def compare_r(self, out, paths, first_root, second_root):
        self.cmd(["Rscript", "--vanilla", HERE / "compare_r.R",
                  first_root, second_root, *paths], out / "comparacion-r.log")

    def reproduce(self, out):
        work = self.work / "reproduction"
        work.mkdir()
        retry = type(self)(self.evidence, self.output, work, self.cache, self.head,
                           self.deployment, product=self.product, reference=self.reference, lot=self.lot)
        retry.progress = self.progress
        retry.build(out)
        marker = json.loads((self.output / "build.json").read_text())
        first = self.output / marker["attempt"]
        builds = [json.loads((folder / "build.json").read_text()) for folder in (first, out)]
        paths = [json.loads((folder / "ruta-build.json").read_text())["installation"]
                 for folder in (first, out)]
        record = {"build": self.product, "structural_semantic": "FAIL",
                  "functional_equivalence": "PENDING (9B, 9C)"}
        try:
            compare(first / "saRa.jmo", out / "saRa.jmo", work, record,
                    partial(self.compare_r, out, paths))
            previous.require(record["archive_hashes"] == [b["archive_sha256"] for b in builds],
                             "JMO hashes differ from the build records")
            record["structural_semantic"] = "PASS"
        except Exception as error:
            record["error"] = str(error)
            raise
        finally:
            previous.json_record(out / "reproducibilidad.json", record)

    def suites(self, out, platform):
        evidence = self.extract(ARCHIVES[-1])
        local = platform == "local"
        work = self.work / f"suite-{platform}"
        work.mkdir()
        sources = previous.archive_source(self.head, work / "tests-source") / SUITE_PATH
        manifest = previous.manifest(sources)
        previous.require(manifest, "Empty test suite")
        manifest_bytes = json.dumps(manifest, sort_keys=True, separators=(",", ":")).encode("utf-8")
        revisions = {"referencia": self.reference, "candidato": self.product}
        previous.json_record(out / "pruebas.json", {
            "test_source": self.head, "manifest_sha256": hashlib.sha256(manifest_bytes).hexdigest(),
            "files": manifest, "revisions": revisions,
        })
        harness = work / "suite.R"
        bootstrap = "" if local else (evidence / "native-bootstrap.R").read_text() + "\n"
        harness.write_text(bootstrap + (HERE / "suite.R").read_text(), encoding="utf-8")
        runner = ["Rscript", "--vanilla"] if local else self.native()
        observed = {}
        signatures = {}
        errors = {}
        archive_log = evidence / ("local-base.log" if local else "native-base.log")
        known = phase5["incidents"](archive_log)
        for label, ref in revisions.items():
            tree = previous.archive_source(ref, work / label)
            destination = tree / SUITE_PATH
            shutil.rmtree(destination)
            shutil.copytree(sources, destination)
            previous.require(previous.manifest(destination) == manifest, f"{label}: different tests")
            try:
                log = self.cmd([*runner, harness, tree], out / f"{label}.log", cwd=tree)
                observed[label] = phase5["counts"](log)
                signatures[label] = phase5["incidents"](log)
            except RuntimeError as error:
                errors[label] = str(error)
        previous.json_record(out / "recuentos.json", observed)
        previous.json_record(out / "incidencias.json", {
            "errors": errors, "historical": list(known.items()),
            **{label: list(value.items()) for label, value in signatures.items()},
        })
        previous.require(not errors, f"Suite execution incomplete: {errors}")
        previous.require(all(value == known for value in signatures.values()),
                         "Suite incident signatures differ from the historical reference")
        previous.require(observed["referencia"] == observed["candidato"],
                         "Full suite counts differed from the fresh phase 6 reference")
        previous.require(observed["candidato"][:3] == ((0, 0, 3) if local else (4, 3, 0)),
                         "Unexpected FAIL/WARN/SKIP profile")

    def units(self):
        yield "9A", "catalogos-fuente", self.source_contracts
        yield "9A", "dependencias", self.runtime
        yield "9A", "preparacion-nativa", self.prepare
        yield "9A", "build", self.build
        yield "9A", "reproducibilidad", self.reproduce
        yield "9A", "catalogos-compilados", self.contracts
        for platform in ("local", "native"):
            yield "9B", f"suite-{platform}", lambda out, p=platform: self.suites(out, p)
            for group in ("abc", "d", "e"):
                yield "9B", f"equivalencia-{group}-{platform}", (
                    lambda out, p=platform, g=group: self.equivalence(
                        out, p, g, reference=self.reference, product=self.product))
        yield "9B", "equivalencia-fase-6", self.numeric
        for locale in previous.LOCALES:
            for analysis in (*six_c["CASES"], *six_c["DISTRIBUTIONS"]):
                yield "9C", f"{locale}-{analysis}", (
                    lambda out, a=analysis, l=locale: self.linux(a, l, out))
            for probe in ("paired", "mann_whitney", "lorenz"):
                yield "9C", f"{locale}-presentacion-{probe}", (
                    lambda out, p=probe, l=locale: six_b.Validation.gui(self, getattr(six_b, p), l, out))
            yield "9C", f"{locale}-omv-anterior", (
                lambda out, l=locale: previous.Validation.gui(self, "omv", l, out))
            yield "9C", f"{locale}-mensajes-graficos", (
                lambda out, l=locale: self.diagnostic_plots(l, out))

    def linux(self, analysis, locale, out):
        if analysis in six_c["DISTRIBUTIONS"]:
            self.targeted_gui(analysis, locale, out)
        else:
            six_c["Validation"].gui(self, analysis, locale, out)
        if analysis in ("umw", "numSummary"):
            options = out / "opciones"
            options.mkdir()
            self.targeted_gui(analysis, locale, options)

    def summary(self):
        super().summary()
        path = self.output / "RESUMEN.md"
        marker = self.output / "reproducibilidad.json"
        reproduction = ""
        if self.status.get("reproducibilidad") in ("Verificado", "Reutilizado"):
            attempt = json.loads(marker.read_text())["attempt"]
            record = json.loads((self.output / attempt / marker.name).read_text())
            reproduction = (
                f"\n- Reproducibilidad binaria del JMO: **{record['binary']}**.\n"
                f"- Equivalencia estructural y semántica de 9A: **{record['structural_semantic']}**.\n"
                "- Equivalencia funcional: **PENDING (9B, 9C)**.\n"
            )
        previous.atomic(path, path.read_text() + reproduction +
                        "\n| Validación manual | Resultado |\n| --- | --- |\n"
                        "| 9C — revisión visual Linux | PENDING |\n"
                        "| 9D — Windows y OMV entre plataformas | PENDING |\n"
                        "| 9E — incidencias, revisión y aceptación | PENDING |\n")


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: signal.raise_signal(signal.SIGINT))
    try:
        previous.main(lot="9", reference=REFERENCE, product=PRODUCT, validation_type=Validation,
                      through_choices=("9A", "9B", "9C"), audit_archives=ARCHIVES,
                      local_runtime_code=DEPENDENCIES)
    except KeyboardInterrupt:
        print("Interrumpido. Repite el comando para reanudar.", file=sys.stderr)
        sys.exit(130)
