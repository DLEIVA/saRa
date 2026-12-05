"""Resumable native validation of 6B: confidence presentation and Lorenz."""

from base64 import b64encode
import json
from pathlib import Path
import signal
import struct
import sys
from urllib.parse import quote
from zipfile import ZipFile

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "6a"))

import validate as previous
from gui import capture, expand, session, translate
from desktop import until

import bivariate
from ordinal import capture_plot
from run_bivariate import catalog
from wilcoxon import numeric, plot_address

REFERENCE = previous.PRODUCT
NAMES = ("Mesura À", "Mesura Ç", "Grup català", "Valors negatius", "Valors zero", "Sense dades")


def fixture(path, locale):
    columns = [list(range(1,9)), list(range(2,10)), [1]*4+[2]*4,
               list(range(-8,0)), [0]*8, [-2147483648]*8]
    fields = [{"name": name, "id": index, "columnType": "Data", "dataType": "Integer",
               "measureType": "Nominal" if index == 3 else "Continuous", "type": "integer",
               "trimLevels": False} for index, name in enumerate(NAMES, 1)]
    with ZipFile(path, "w") as archive:
        archive.writestr("meta", "Manifest-Version: 1.0\nData-Archive-Version: 1.0.2\n"
                         "jamovi-Archive-Version: 11.0\nCreated-By: saRa 6B fixture\n")
        archive.writestr("metadata.json", json.dumps({
            "document": {"resultsLanguage": locale},
            "dataSet": {"rowCount": 8, "columnCount": len(fields), "fields": fields}
        }, ensure_ascii=False))
        archive.writestr("xdata.json", json.dumps({
            NAMES[2]: {"labels": [[1, "Sèrie A", "1", True, False, False],
                                  [2, "Segona sèrie", "2", True, False, False]]}
        }, ensure_ascii=False))
        archive.writestr("data.bin", b"".join(struct.pack("<8i", *column) for column in columns))


def controls(gui, tr, labels):
    expand(gui)
    for label in labels:
        bivariate.set_control(gui, "label", tr(label), '.querySelector("input").checked', True)


def ci_table(state, name):
    key = b64encode(name.encode()).decode()
    return next((table for table in state["tables"] if table["id"] == key), None)


def paired(gui, tr, out):
    gui.open("wilcoxT")
    controls(gui, tr, ("Median confidence intervals", "Descriptive plots"))
    bivariate.set_control(gui, "label:has(#exact)", tr("Exact"), '.querySelector("input").checked', True)
    for name in NAMES[:2]:
        bivariate.transfer(gui, name, 0)
    template = tr("{ciWidth}% Confidence Interval")

    def ready(state):
        table = ci_table(state, "cisMedps")
        return (table and len(table["rows"]) == 2
                and any(template.replace("{ciWidth}", width) in cell
                        for row in table["header"] for cell in row for width in ("99.22", "99,22")))

    context, state = gui.settle(ready)
    table = ci_table(state, "cisMedps")
    for row, name, med, low, high in zip(table["rows"], NAMES, (4.5, 5.5), (1, 2), (8, 9)):
        previous.require(row[-4] == name, "Literal variable name in paired CI")
        for rendered, expected in zip(row[-3:], (med, low, high), strict=True):
            numeric(rendered.replace(",", "."), expected)
    plot = plot_address(gui, context, NAMES[:2])
    asset, png = capture_plot(gui, context, plot, None, None)
    capture(out, gui)("wilcoxon", context, state, list(NAMES[:2]), plot=(plot, asset, png))


def mann_whitney(gui, tr, out):
    gui.open("umw")
    controls(gui, tr, ("Group median confidence intervals", "Descriptive plots"))
    bivariate.transfer(gui, NAMES[0], 0)
    bivariate.transfer(gui, NAMES[2], 1)
    template = tr("{ciWidth}% Confidence Interval")

    def ready(state):
        table = ci_table(state, "cisMed")
        return (table and len(table["rows"]) == 2
                and any(template.replace("{ciWidth}", "100") in cell
                        for row in table["header"] for cell in row))

    context, state = gui.settle(ready)
    table = ci_table(state, "cisMed")
    for row, group, expected in zip(table["rows"], ("Sèrie A", "Segona sèrie"), (2.5, 6.5)):
        previous.require(row[-4] == group, "Literal group name in median CI")
        numeric(row[-3].replace(",", "."), expected)
        previous.require(row[-2].splitlines()[0] in ("−Inf", "-Inf", "−∞", "-∞")
                         and row[-1].splitlines()[0] in ("Inf", "∞"), "Signed unbounded limits")
    plot = "plots/" + quote(json.dumps(NAMES[0], ensure_ascii=False), safe="") + "/desc"
    asset, png = capture_plot(gui, context, plot, None, None)
    capture(out, gui)("mann-whitney", context, state, [NAMES[0], NAMES[2]], plot=(plot, asset, png))


def lorenz(gui, tr, out):
    gui.open("numSummary")
    controls(gui, tr, ("Lorenz curve",))
    for name in (NAMES[0], *NAMES[3:]):
        gui.variable(name)
        until(lambda: any(name in box["selected"] for box in bivariate.target_state(gui)),
              f"Selected Lorenz variable: {name}")
    context, state = gui.settle(lambda s: all(name in s["titles"] for name in (NAMES[0], *NAMES[3:])))
    images = []
    for name in (NAMES[0], *NAMES[3:]):
        plot = "plots/" + quote(json.dumps(name, ensure_ascii=False), safe="") + "/lorenz"
        asset, png = capture_plot(gui, context, plot, None, None)
        images.append((plot, asset, png))
    capture(out, gui)("lorenz", context, state, [NAMES[0], *NAMES[3:]], images=images)


class Validation(previous.Validation):
    def summary(self):
        super().summary()
        report = self.output / "RESUMEN.md"
        previous.atomic(report, report.read_text() +
                        "\nF6-03 · Limitación aceptada para 1.0.1. Se conserva el formato numérico "
                        "nativo de jamovi para mantener los valores, la precisión, la exportación "
                        "y la compatibilidad OMV. Las reglas de texto se aplican donde corresponda.\n")

    def contracts(self, out):
        base = previous.archive_source(self.reference, self.work / "reference-contracts")
        candidate = previous.archive_source(self.product, self.work / "candidate-contracts")
        for path in (candidate / "jamovi").glob("*.yaml"):
            previous.require(path.read_bytes() == (base / path.relative_to(candidate)).read_bytes(),
                             f"Numeric result or option schema changed: {path.name}")
        module = self.module()
        for locale in previous.LOCALES[1:]:
            path = Path("jamovi/i18n") / f"{locale}.po"
            approved = previous.po_entries(candidate / path)
            previous.check_terminology(locale, approved)
            actual = {key: values[0] for key, values in catalog(module, locale).items() if key}
            previous.check_terminology(locale, actual)
            previous.require(actual == approved, f"{locale}: compiled catalogue differs from source")
        previous.json_record(out / "ayudas-y-etiquetas.json", previous.approved_terms())

    def numeric(self, out):
        for label, ref in (("reference", self.reference), ("candidate", self.product)):
            source = previous.archive_source(ref, self.work / f"numeric-{label}")
            self.cmd(["Rscript", "--vanilla", HERE / "numeric.R", source, out / f"{label}.rds"],
                     out / f"{label}.log", cwd=source)
            if label == "candidate":
                self.cmd(["Rscript", "--vanilla", "-e",
                          "pkgload::load_all(); testthat::test_file("
                          "'tests/testthat/test-6b-presentation.R',stop_on_failure=TRUE)"],
                         out / "presentation.log", cwd=source)
        self.cmd(["Rscript", "--vanilla", previous.ROOT / "scripts/5f/compare.R",
                  out / "reference.rds", out / "candidate.rds"], out / "comparison.log")

    def gui(self, check, locale, out):
        module = self.module()
        messages = catalog(module, locale)

        def tr(text):
            return translate(messages, locale, text)

        with session(module, locale, lambda path: fixture(path, locale),
                     "presentation.omv", self.work, out) as gui:
            check(gui, tr, out)

    def units(self):
        yield "6B", "build", self.build
        yield "6B", "contratos", self.contracts
        yield "6B", "equivalencia-numerica", self.numeric
        for locale in previous.LOCALES:
            for name, check in (("wilcoxon", paired), ("mann-whitney", mann_whitney), ("lorenz", lorenz)):
                yield "6B", f"{locale}-{name}", lambda out, c=check, l=locale: self.gui(c, l, out)


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: signal.raise_signal(signal.SIGINT))
    try:
        previous.main(lot="6B", reference=REFERENCE, product=None, validation_type=Validation)
    except KeyboardInterrupt:
        print("Interrumpido. Repite el comando para reanudar.", file=sys.stderr)
        sys.exit(130)
