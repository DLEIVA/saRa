"""Resumable Linux checks for selection visibility, KS notes and OMV persistence."""

from base64 import b64encode
import importlib.util
import json
from pathlib import Path
import shutil
import signal
import struct
import sys
from zipfile import ZipFile

import yaml

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location("validate_6b", HERE.parent / "6b/validate_6b.py")
six_b = importlib.util.module_from_spec(spec)
spec.loader.exec_module(six_b)
previous = six_b.previous

from desktop import until
from gui import PHASE5, expand, session, translate
from omv import read_fixture
from run_bivariate import catalog, save
from bivariate import set_control, target_state, transfer

REFERENCE = "1cfb823699e6b7fc8c8d0be00aeaaa45625be61c"
X, Y, GROUP, _, CONSTANT, _ = six_b.NAMES
NOM, ORD, ORD2 = "Categoria B", "Ordre À", "Ordre Ç"
KS_NOTE = ("Normal parameters are estimated from these data; this p-value is uncorrected. "
           "Use the Lilliefors test for corrected inference.")
DIAGNOSTIC = "Requires a non-constant variable"
# Explicit labels match .u.yaml overrides, otherwise .a.yaml supplies the label.
CASES = {
    "numSummary": ((X,), "indicesnum", ("Lorenz curve",)),
    "ordSummary": ((ORD,), "indicesord", ("Bar plot",)),
    "catSummary": ((GROUP,), "indices", ("Mode", "Bar plot")),
    "bivnum": ((X, Y), "asocind", ("Scatterplot",)),
    "bivcat": ((GROUP, NOM), "freqs", ("Bar plot",)),
    "bivord": ((ORD, ORD2), "freqs", ("Heatmap",)),
    "bivmix": ((X, GROUP), "indicesnum", ("Histogram",)),
    "testnorm": ((X,), "normtests", ("Histogram",)),
    "umw": ((X, GROUP), "mwutest", ("Median CIs", "Descriptive plots")),
    "wilcoxT": ((X, Y), "wilcoxttest", ("Median confidence intervals", "Descriptive plots")),
}
DISTRIBUTIONS = {
    "contvars": ("ContInfoTab", "exp", "Exponential", "norm", "Normal"),
    "discvars": ("InfoTab", "poiss", "Poisson", "binom", "Binomial"),
}


def fixture(path, locale):
    six_b.fixture(path, locale)
    with ZipFile(path) as archive:
        files = {name: archive.read(name) for name in archive.namelist()}
    metadata = json.loads(files["metadata.json"])
    dataset = metadata["dataSet"]
    levels = json.loads(files["xdata.json"])
    for field in dataset["fields"]:
        levels.setdefault(field["name"], {"labels": []})
    data = files["data.bin"]
    for name, measure, values in ((NOM, "Nominal", (1, 2)*4),
                                  (ORD, "Ordinal", (1, 2, 1, 2, 1, 2, 2, 2)),
                                  (ORD2, "Ordinal", (1, 1, 1, 2, 2, 2, 1, 2))):
        dataset["fields"].append(dict(dataset["fields"][2], name=name,
                                      id=len(dataset["fields"])+1, measureType=measure))
        levels[name] = levels[GROUP]
        data += struct.pack("<8i", *values)
    dataset["columnCount"] = len(dataset["fields"])
    files.update({"metadata.json": json.dumps(metadata), "xdata.json": json.dumps(levels),
                  "data.bin": data})
    with ZipFile(path, "w") as archive:
        for name, content in files.items():
            archive.writestr(name, content)


def shown_images(gui, context):
    return gui.js("""[...document.querySelectorAll('jmv-results-image')]
        .filter(node => node.checkVisibility({checkOpacity:true, checkVisibilityCSS:true}))
        .map(node => {
            const image = node.querySelector('.jmv-results-image-image');
            return [image?.dataset.address, !!image?.style.backgroundImage];
        })""", context)


def table_for(state, name):
    key = b64encode(name.encode()).decode()
    return next((table for table in state["tables"] if table["id"] == key), None)


def move(gui, name, axis, remove=False):
    transfer(gui, name, axis, remove=remove)
    until(lambda: ((name in target_state(gui)[axis]["selected"]) != remove),
          f"Variable transfer: {name}")


def record(gui, out, stage, context, state):
    images = shown_images(gui, context)
    data = {"titles": state["titles"], "tables": state["tables"], "images": images,
            "targets": target_state(gui), "controls": state["controls"]}
    previous.json_record(out / f"{stage}.json", data)
    gui.cdp.screenshot(gui.page, out / f"{stage}.png")
    return data


def selection(gui, analysis, title, tr, out):
    names, table_id, controls = CASES[analysis]

    def empty(stage):
        context, state = gui.settle(lambda s: s["titles"] == [title] and not s["tables"])
        previous.require(not shown_images(gui, context), f"{stage}: visible residual image")
        record(gui, out, stage, context, state)

    def valid(stage):
        def ready(state):
            table = table_for(state, table_id)
            return title in state["titles"] and table and bool(table["rows"])
        context, state = gui.settle(ready)
        until(lambda: (images := shown_images(gui, context)) and all(i[1] for i in images),
              "Visible rendered image")
        return record(gui, out, stage, context, gui.state(context))

    empty("inicio")
    expand(gui)
    for label in controls:
        set_control(gui, "label", tr(label), '.querySelector("input").checked', True)
    empty("sin-seleccion-opciones-activas")
    if len(names) == 2:
        move(gui, names[0], 0)
        empty("parcial")
    elif analysis == "testnorm":
        move(gui, GROUP, 1)
        empty("parcial")
    axis = 0 if len(names) == 1 or analysis == "wilcoxT" else 1
    move(gui, names[-1], axis)
    original = valid("valido")
    if analysis == "testnorm":
        def notes(expect_parameters, expect_diagnostic):
            def ready(state):
                table = table_for(state, table_id)
                if not table:
                    return False
                footer = " ".join(cell for row in table["footer"] for cell in row)
                return ((tr(KS_NOTE) in footer) == expect_parameters and
                        (tr(DIAGNOSTIC) in footer) == expect_diagnostic)
            return gui.settle(ready)

        notes(True, False)
        move(gui, CONSTANT, 0)
        context, state = notes(True, True)
        record(gui, out, "ks-mixto", context, state)
        move(gui, X, 0, remove=True)
        context, state = notes(False, True)
        record(gui, out, "ks-diagnostico", context, state)
        move(gui, CONSTANT, 0, remove=True)
    else:
        move(gui, names[-1], axis, remove=True)
    empty("retirada")
    if analysis == "wilcoxT":
        for name in names:
            if name not in target_state(gui)[axis]["selected"]:
                move(gui, name, axis)
    else:
        move(gui, names[-1], axis)
    recovered = valid("recuperado")
    for key in ("titles", "tables", "targets", "images"):
        previous.require(recovered[key] == original[key], f"Recovery: {key}")
    return recovered


def distribution(gui, analysis, title, tr, out):
    table_id, alternate, alternate_label, default, default_label = DISTRIBUTIONS[analysis]
    context, state = gui.settle(lambda s: title in s["titles"] and len(s["tables"]) >= 3)
    initial = record(gui, out, "inicio", context, state)["tables"]
    expand(gui)
    for stage, name, label in (("otra-familia-valida", alternate, alternate_label),
                                ("recuperado", default, default_label)):
        set_control(gui, f"label:has(#{name})", tr(label), '.querySelector("input").checked', True)
        def ready(state):
            table = table_for(state, table_id)
            return table and (state["tables"] == initial if stage == "recuperado"
                              else state["tables"] != initial)
        context, state = gui.settle(ready)
        record(gui, out, stage, context, state)



def select_saved(gui, analysis):
    selector = json.dumps(
        f'.jmv-results-container[data-analysis-name="{analysis}"]')
    result = f"document.querySelector({selector})"

    until(lambda: gui.js(f"!!({result})"),
          f"Saved analysis: {analysis}")

    if not gui.js(
            f"({result}).getAttribute('aria-current') === 'true'"):
        gui.js(f"({result}).focus()")
        key = {"key": "Enter", "code": "Enter",
               "windowsVirtualKeyCode": 13,
               "nativeVirtualKeyCode": 13}
        for action in ("keyDown", "keyUp"):
            gui.cdp.request("Input.dispatchKeyEvent",
                             dict(key, type=action), gui.page)

    option = json.dumps(f"saRa-{analysis}")
    until(lambda: gui.js(
        f"({result}).getAttribute('aria-current') === 'true' && "
        f"!!document.getElementById({option})?.getClientRects().length"),
        f"Selected saved analysis: {analysis}")
    gui.options()


class Validation(previous.Validation):
    def contracts(self, out):
        base = previous.archive_source(self.reference, self.work / "reference-contracts")
        candidate = previous.archive_source(self.product, self.work / "candidate-contracts")
        for path in (candidate / "jamovi").rglob("*"):
            if not path.is_file():
                continue
            original = base / path.relative_to(candidate)
            if path.name.endswith(".r.yaml"):
                old, new = (yaml.safe_load(p.read_text()) for p in (original, path))
                for before, after in zip(old["items"], new["items"], strict=True):
                    before.pop("visible", None)
                    after.pop("visible", None)
                previous.require(old == new, f"Result contract changed: {path.name}")
            else:
                previous.require(path.read_bytes() == original.read_bytes(), str(path.name))
        for locale in previous.LOCALES[1:]:
            approved = previous.po_entries(candidate / "jamovi/i18n" / f"{locale}.po")
            actual = {key: values[0] for key, values in catalog(self.module(), locale).items() if key}
            previous.require(actual == approved, f"{locale}: compiled catalogue differs from source")
        previous.json_record(out / "contratos.json", {"reference": self.reference, "candidate": self.product})

    def numeric(self, out):
        for label, ref in (("reference", self.reference), ("candidate", self.product)):
            source = previous.archive_source(ref, self.work / f"numeric-{label}")
            self.cmd(["Rscript", "--vanilla", HERE / "numeric.R", source, out / f"{label}.rds"],
                     out / f"{label}.log", cwd=source)
            if label == "candidate":
                self.cmd(["Rscript", "--vanilla", "-e",
                          "pkgload::load_all(); testthat::test_file("
                          "'tests/testthat/test-6c-states.R',stop_on_failure=TRUE)"],
                         out / "states.log", cwd=source)
        self.cmd(["Rscript", "--vanilla", previous.ROOT / "scripts/5f/compare.R",
                  out / "reference.rds", out / "candidate.rds"], out / "comparison.log")

    def gui(self, analysis, locale, out):
        module = self.module()
        messages = catalog(module, locale)

        def tr(text):
            return translate(messages, locale, text)

        source = previous.ROOT / "jamovi" / f"{analysis.lower()}.a.yaml"
        title = tr(yaml.safe_load(source.read_text())["title"])
        saved = out / "guardado.omv"
        with session(module, locale, lambda path: fixture(path, locale), "states.omv", self.work, out) as gui:
            gui.open(analysis)
            if analysis in DISTRIBUTIONS:
                distribution(gui, analysis, title, tr, out)
                return
            expected = selection(gui, analysis, title, tr, out)
            if analysis not in ("bivord", "testnorm", "wilcoxT"):
                return
            data = read_fixture(gui.fixture_path)
            previous.require(save(gui, saved) == data, "Saved OMV data")
        with session(module, locale, lambda path: shutil.copyfile(saved, path),
                     "reopen.omv", self.work, out) as gui:
            select_saved(gui, analysis)
            saved_title = tr(yaml.safe_load(
                source.with_name(f"{analysis.lower()}.r.yaml").read_text()
            )["title"])
            context, state = gui.settle(
                lambda s: s["tables"] == expected["tables"]
                and bool(s["titles"])
                and s["titles"][0] in (title, saved_title)
                and s["titles"][1:] == expected["titles"][1:])
            until(lambda: shown_images(gui, context) == expected["images"], "Reopened plot images")
            reopened = record(gui, out, "reabierto", context, state)
            previous.require(reopened["targets"] == expected["targets"], "Reopened variable selections")
            previous.require(save(gui, out / "reabierto.omv") == data, "Reopened OMV data")

        schema, = (self.deployment / "files/lib").glob("python*/site-packages/jamovi/server/jamovi_pb2.py")
        sys.path.insert(0, str(schema.parent))
        try:
            from jamovi_pb2 import AnalysisResponse
        finally:
            sys.path.pop(0)

        def options(path):
            with ZipFile(path) as archive:
                entry, = (name for name in archive.namelist() if name.endswith(f" {analysis}/analysis"))
                item = AnalysisResponse.FromString(archive.read(entry))
                return item.name, item.ns, item.options

        previous.require(options(saved) == options(out / "reabierto.omv"), "Persisted OMV options")

    def units(self):
        yield "6C", "build", self.build
        yield "6C", "contratos", self.contracts
        yield "6C", "equivalencia-numerica", self.numeric
        for locale in previous.LOCALES:
            for analysis in (*CASES, *DISTRIBUTIONS):
                yield "6C", f"{locale}-{analysis}", lambda out, a=analysis, l=locale: self.gui(a, l, out)


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: signal.raise_signal(signal.SIGINT))
    try:
        previous.main(lot="6C", reference=REFERENCE, product=None, validation_type=Validation)
    except KeyboardInterrupt:
        print("Interrumpido. Repite el comando para reanudar.", file=sys.stderr)
        sys.exit(130)
