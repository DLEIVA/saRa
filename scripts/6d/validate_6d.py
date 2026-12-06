"""Resumable Linux checks for distribution errors and plot messages."""

import json
from pathlib import Path
import runpy
import shutil
import signal
import sys
import time
from urllib.parse import quote
from zipfile import ZipFile

import yaml

HERE = Path(__file__).resolve().parent
six_c = runpy.run_path(str(HERE.parent / "6c/validate_6c.py"))
previous = six_c["previous"]

from desktop import PAINT, until
from gui import expand, session, translate
from omv import read_fixture
from ordinal import capture_plot, plot_node
from run_bivariate import catalog, save

REFERENCE = "459edb646c4dd8de8d1e3269b62684e5eb95c7a1"
T_ERROR = "Scale, rate and degrees of freedom must be positive"
UNIFORM_ERROR = "Uniform minimum must be smaller than maximum"
DISCRETE_ERROR = "Binomial size must be a non-negative integer and probability between 0 and 1"
CONT_PLOTS = dict(contpdfplot="contppdf", contcdfplot="contpcdf", contsurvplot="contpsurv",
                  contintervplot="contpinterv", conticdfplot="contpicdf")


def labels_for(analysis):
    stem = previous.ROOT / "jamovi" / analysis.lower()
    schema = yaml.safe_load(stem.with_suffix(".a.yaml").read_text())
    ui = yaml.safe_load(stem.with_suffix(".u.yaml").read_text())
    labels = {item["name"]: item.get("title") for item in schema["options"]}
    for item in schema["options"]:
        for choice in item.get("options", []):
            labels[choice["name"]] = choice["title"]

    def overrides(items):
        for item in items:
            if "name" in item and "label" in item:
                labels[item["name"]] = item["label"]
            overrides(item.get("children", []))

    overrides(ui["children"])
    return schema["title"], labels


def control(gui, name, label, kind):
    context, _ = gui.options()
    return context, f"""(() => {{
        const id = {json.dumps(name)};
        const inputs = [...document.querySelectorAll('input')].filter(node =>
            node.type === {json.dumps(kind)} && !node.disabled && node.getClientRects().length);
        return inputs.find(node => [node.id, node.name, node.dataset.name].includes(id))
            || (() => {{
                const matches = inputs.filter(node =>
                    [node.getAttribute('aria-label'),
                     ...[...node.labels].map(label =>
                         label.innerText.trim())
                    ].includes({json.dumps(label)}));
                const plotOptions = [
                    'contppdf', 'contpcdf', 'contpsurv',
                    'contpinterv', 'contpicdf', 'ppmf'
                ];
                return plotOptions.includes(id)
                    ? matches.at(-1) : matches[0];
            }})();
    }})()"""


def check(gui, name, label, kind):
    context, node = control(gui, name, label, kind)
    until(lambda: gui.js(f"!!({node})", context), f"Control {name}")
    gui.js(f"(() => {{ const n = {node}; if (!n.checked) (n.labels[0] || n).click(); }})()", context)
    until(lambda: gui.js(f"({node})?.checked === true", context), f"Selected {name}")


def edit(gui, name, label, value):
    context, node = control(gui, name, label, "text")
    if not gui.js(f"!!({node})", context):
        context, node = control(gui, name, label, "number")
    until(lambda: gui.js(f"!!({node})", context), f"Field {name}")
    gui.js(f"""(() => {{
        const input = {node};
        input.focus();
        input.value = {json.dumps(value)};
        input.dispatchEvent(new Event('input', {{bubbles:true}}));
        input.dispatchEvent(new Event('change', {{bubbles:true}}));
        input.blur();
    }})()""", context)
    until(lambda: gui.js(f"({node})?.value === {json.dumps(value)}", context), f"Value retained in {name}")


def capture(gui, context, out, stage, plot_ids=()):
    state = gui.state(context)
    previous.json_record(out / f"{stage}.json", state)
    for plot_id in plot_ids:
        _, png = capture_plot(gui, context, plot_id, None, None)
        (out / f"{stage}-{plot_id.replace('/', '_')}.png").write_bytes(png)
    gui.cdp.screenshot(gui.page, out / f"{stage}.png")
    return state


def ready(gui, expected):
    context = until(gui.results_context, "Results frame")

    def updated():
        state = gui.state(context)
        return not state["errors"] and expected(state)

    until(updated, "Updated distribution results")
    return gui.settle(expected)


def reject(gui, context, titles, message):
    start = None

    def settled():
        nonlocal start
        state = gui.state(context)
        visible = gui.js("""[...document.querySelectorAll('jmv-results-image')]
            .some(node => node.getClientRects().length)""", context)
        if (message not in state["errors"] or state["tables"] or visible
                or not any(title in state["titles"] for title in titles) or not gui.js(PAINT, context)):
            start = None
            return None
        start = time.monotonic() if start is None else start
        return time.monotonic() - start > .7

    until(settled, f"Localized rejection without visible tables or image slots: {message}")


def narrow(gui, context, out, plot_id, width=340):
    node = plot_node(plot_id)
    before, _ = capture_plot(gui, context, plot_id, None, None)
    old_width = gui.js(f"({node}).offsetWidth", context)
    previous.require(old_width > width, f"{plot_id}: expected a wider initial plot")
    gui.js(f"""(async () => {{
        const node = {node};
        node.scrollIntoView({{
            block: 'center', inline: 'nearest'
        }});

        node.dispatchEvent(new PointerEvent(
            'pointerdown', {{bubbles: true}}));

        await new Promise(resolve =>
            setTimeout(resolve, 200));

        const image = node.closest('jmv-results-image');
        const steps = Math.ceil(
            (parseInt(node.style.width) - {width}) / 10);

        for (let i = 0; i < steps; i++) {{
            image.dispatchEvent(new KeyboardEvent(
                'keydown', {{
                    key: 'ArrowLeft',
                    ctrlKey: true,
                    bubbles: true,
                    cancelable: true
                }}));
        }}
    }})()""", context)

    time.sleep(0.8)

    def resized():
        from ordinal import ready_plot
        import base64

        asset = ready_plot(gui, context, plot_id, None)
        if not asset:
            return None

        if (asset["size"][0] < before["size"][0]
                and gui.js(f"({node}).offsetWidth <= {width}", context)
                and gui.js(PAINT, context)):
            return asset, base64.b64decode(
                asset["png"], validate=True)
        return None

    after, png = until(resized, "Regenerated narrow PNG")
    previous.require(after["size"][0] < before["size"][0]
                     and gui.js(f"({node}).offsetWidth <= {width}", context),
                     f"{plot_id}: expected a narrower rendered PNG")
    (out / f"estrecho-{plot_id.replace('/', '_')}.png").write_bytes(png)
    previous.json_record(out / f"tamanos-{plot_id.replace('/', '_')}.json",
                         {"habitual": before["size"], "estrecho": after["size"]})
    gui.cdp.screenshot(gui.page, out / f"estrecho-vista-{plot_id.replace('/', '_')}.png")


class Validation(six_c["Validation"]):
    def contracts(self, out):
        previous.require(not previous.git("diff", "--name-only", self.reference, self.product,
                                          "--", "jamovi", "DESCRIPTION", "NAMESPACE"),
                         "Changed YAML, translations or package contract")
        super().contracts(out)

    def numeric(self, out):
        entry = self.work / "numeric.R"
        shutil.copyfile(HERE / "numeric.R", entry)
        for runtime in ("local", "integrado"):
            runner = ["Rscript", "--vanilla"]
            if runtime == "integrado":
                runner = ["flatpak", "run", "--unshare=network", f"--filesystem={self.work}",
                          f"--filesystem={out}", f"--env=TMPDIR={self.tmp}",
                          "--command=Rscript", previous.APP, "--vanilla"]
            for label, ref in (("base", self.reference), ("candidato", self.product)):
                source = self.work / label
                if not source.exists():
                    previous.archive_source(ref, source)
                output = out / f"{runtime}-{label}.rds"
                args = [entry, source, output, self.module() / "R"]
                self.cmd([*runner, *args, "capture"], out / f"{runtime}-{label}.log", cwd=source)
                if label == "candidato":
                    self.cmd([*runner, *args, "test"], out / f"{runtime}-pruebas.log", cwd=source)
            self.cmd(["Rscript", "--vanilla", previous.ROOT / "scripts/5f/compare.R",
                      out / f"{runtime}-base.rds", out / f"{runtime}-candidato.rds"],
                     out / f"{runtime}-comparacion.log")

    def options_payload(self, path, analysis):
        schema, = (self.deployment / "files/lib").glob("python*/site-packages/jamovi/server/jamovi_pb2.py")
        sys.path.insert(0, str(schema.parent))
        try:
            from jamovi_pb2 import AnalysisResponse
        finally:
            sys.path.pop(0)
        with ZipFile(path) as archive:
            entry, = (item for item in archive.namelist() if item.endswith(f" {analysis}/analysis"))
            item = AnalysisResponse.FromString(archive.read(entry))
        return item.name, item.ns, item.options

    def gui(self, analysis, locale, out):
        module = self.module()
        messages = catalog(module, locale)

        def tr(message):
            return translate(messages, locale, message)

        title, labels = labels_for(analysis)
        native_title = yaml.safe_load(
            (previous.ROOT / "jamovi" / f"{analysis}.r.yaml").read_text())["title"]
        titles = (tr(title), tr(native_title))
        saved = out / "guardado.omv"
        continuous = analysis == "contvars"
        ids = ("ContInfoTab", "Contprobstab", "Contquantstab") if continuous else (
            "InfoTab", "probstab", "quantstab")
        plots = CONT_PLOTS if continuous else {"pmfplot": "ppmf"}

        def table_state(state, family, parameter=""):
            tables = [six_c["table_for"](state, name) for name in ids]
            return (all(table and table["rows"] for table in tables)
                    and any(len(row) >= 2 and row[0] == family
                            and (not parameter or row[1].split(";")[0] == parameter)
                            for row in tables[0]["rows"]))

        with session(module, locale, lambda path: six_c["fixture"](path, locale),
                     "states.omv", self.work, out) as gui:
            gui.open(analysis)
            expand(gui)
            for checkbox in plots.values():
                check(gui, checkbox, tr(labels[checkbox]), "checkbox")
            if continuous:
                check(gui, "tdist", tr(labels["tdist"]), "radio")
                edit(gui, "tnu", tr(labels["tnu"]), "1")
                edit(gui, "contpqvalue", tr(labels["contpqvalue"]), "1")
            else:
                edit(gui, "binomn", tr(labels["binomn"]), "1000")
                edit(gui, "ppvalue", tr(labels["ppvalue"]), "500")
            family = "t" if continuous else tr("Binomial")
            parameter = "ν: 1" if continuous else "n: 1000"
            context, _ = ready(gui, lambda s: tr(title) in s["titles"] and table_state(s, family, parameter))
            initial = capture(gui, context, out, "habitual", plots)["tables"]
            name, invalid, valid, message = (("tnu", "-1", "1", T_ERROR) if continuous else
                                            ("binomp", "-1", "0.5", DISCRETE_ERROR))
            edit(gui, name, tr(labels[name]), invalid)
            reject(gui, context, titles, tr(message))
            capture(gui, context, out, "rechazo")
            inactive = "norm" if continuous else "poiss"
            active = "tdist" if continuous else "binom"
            check(gui, inactive, tr(labels[inactive]), "radio")
            ready(gui, lambda s: table_state(s, tr("Normal" if continuous else "Poisson")))
            check(gui, active, tr(labels[active]), "radio")
            reject(gui, context, titles, tr(message))
            edit(gui, name, tr(labels[name]), valid)
            ready(gui, lambda s: s["tables"] == initial)
            if continuous:
                check(gui, "unif", tr(labels["unif"]), "radio")
                ready(gui, lambda s: table_state(s, tr("Uniform")))
                edit(gui, "unifmin", tr(labels["unifmin"]), "1")
                reject(gui, context, titles, tr(UNIFORM_ERROR))
                capture(gui, context, out, "rechazo-uniforme")
                edit(gui, "unifmin", tr(labels["unifmin"]), "0")
                check(gui, active, tr(labels[active]), "radio")
                ready(gui, lambda s: s["tables"] == initial)
            capture(gui, context, out, "recuperado", plots)
            data = read_fixture(gui.fixture_path)
            previous.require(save(gui, saved) == data, "Saved continuous and categorical fields")

        with session(module, locale, lambda path: shutil.copyfile(saved, path),
                     "reopen.omv", self.work, out) as gui:
            six_c["select_saved"](gui, analysis)
            context, _ = gui.settle(lambda s: s["tables"] == initial and bool(s["titles"])
                                    and s["titles"][0] in titles)
            capture(gui, context, out, "reabierto", plots)
            reopened = out / "reabierto.omv"
            previous.require(save(gui, reopened) == data, "Reopened OMV data")
            previous.require(self.options_payload(saved, analysis) == self.options_payload(reopened, analysis),
                             "Reopened OMV options")
            for plot_id in plots:
                previous.json_record(
                    out / f"manual-{plot_id.replace('/', '_')}.json",
                    {"status": "PENDING_MANUAL",
                     "criterion": "Native narrow plot rendering",
                     "plot": plot_id})

    def diagnostic_plots(self, locale, out):
        module = self.module()
        messages = catalog(module, locale)
        names = six_c["six_b"].NAMES
        analysis = "numSummary"
        _, labels = labels_for(analysis)
        with session(module, locale, lambda path: six_c["fixture"](path, locale),
                     "messages.omv", self.work, out) as gui:
            gui.open(analysis)
            expand(gui)
            for option in ("lorenz", "qq"):
                check(gui, option, translate(messages, locale, labels[option]), "checkbox")
            for variable in names[3:]:
                six_c["move"](gui, variable, 0)
            context, _ = gui.settle(lambda s: all(variable in s["titles"] for variable in names[3:]))
            plots = [f"plots/{quote(json.dumps(variable, ensure_ascii=False), safe='')}/lorenz"
                     for variable in names[3:]]
            plots.append(f"plots/{quote(json.dumps(names[4], ensure_ascii=False), safe='')}/qq")
            capture(gui, context, out, "habitual", plots)
            for plot in plots:
                previous.json_record(
                    out / f"manual-{plot.replace('/', '_')}.json",
                    {"status": "PENDING_MANUAL",
                     "criterion": "Native narrow plot rendering",
                     "plot": plot})

    def units(self):
        yield "6D", "build", self.build
        yield "6D", "contratos", self.contracts
        yield "6D", "equivalencia-numerica", self.numeric
        for locale in previous.LOCALES:
            for analysis in ("contvars", "discvars"):
                yield "6D", f"{locale}-{analysis}", lambda out, a=analysis, l=locale: self.gui(a, l, out)
            yield "6D", f"{locale}-mensajes-graficos", lambda out, l=locale: self.diagnostic_plots(l, out)


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: signal.raise_signal(signal.SIGINT))
    try:
        previous.main(lot="6D", reference=REFERENCE, product=None, validation_type=Validation)
    except KeyboardInterrupt:
        print("Interrumpido. Repite el comando para reanudar.", file=sys.stderr)
        sys.exit(130)
