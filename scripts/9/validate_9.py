"""Coordinate the existing saRa audit checks against the fixed phase 9 candidate."""

import json
from pathlib import Path
import runpy
import shutil
import signal
import sys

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
        previous.require(not previous.git("diff", "--name-only", PRODUCT, self.head, "--",
                                          "tests", "docs/development/PHASE_7_8_INVENTORY.json",
                                          "scripts/6a/terminology.json", "scripts/7-8/terminology.json"),
                         "Tests or approved linguistic inputs differ from the fixed candidate")
        previous.require(not previous.git("diff", "--name-only", REFERENCE, PRODUCT, "--", "tests/testthat"),
                         "Recorded suite expectation requires identical testthat sources")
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

    def reproduce(self, out):
        work = self.work / "reproduction"
        work.mkdir()
        retry = type(self)(self.evidence, self.output, work, self.cache, self.head,
                           self.deployment, product=self.product, reference=self.reference, lot=self.lot)
        retry.progress = self.progress
        retry.build(out)
        marker = json.loads((self.output / "build.json").read_text())
        first = json.loads((self.output / marker["attempt"] / "build.json").read_text())
        second = json.loads((out / "build.json").read_text())
        previous.require(first["module_files"] == second["module_files"],
                         "Native builds differed in extracted payload")
        previous.json_record(out / "reproducibilidad.json", {
            "build": self.product, "payload_identical": True,
            "archive_hashes": [first["archive_sha256"], second["archive_sha256"]],
        })

    def suites(self, out, platform):
        evidence = self.extract(ARCHIVES[-1])
        local = platform == "local"
        harness = self.work / "native-suite.R"
        shutil.copyfile(evidence / "native-suite.R", harness)
        observed = {}
        signatures = {}
        for label, ref in (("referencia", self.reference), ("candidato", self.product)):
            tree = previous.archive_source(ref, self.work / f"{platform}-{label}")
            command = (["Rscript", "--vanilla", "-e", "devtools::load_all(); devtools::test()"]
                       if local else [*self.native(), harness, tree])
            log = self.cmd(command, out / f"{label}.log", cwd=tree, expected=0 if local else 1)
            observed[label] = phase5["counts"](log)
            signatures[label] = phase5["incidents"](log)
        archive_log = evidence / ("local-base.log" if local else "native-base.log")
        known = phase5["incidents"](archive_log)
        previous.json_record(out / "recuentos.json", observed)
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
        previous.atomic(path, path.read_text() +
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
