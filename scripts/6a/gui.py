"""Presentation and persistence probes using the phase 5 CDP and analysis oracles."""

from contextlib import contextmanager
import json
from pathlib import Path
import runpy
import shutil
import struct
import sys
from zipfile import ZipFile

import bivariate
from desktop import desktop, until
from omv import make_fixture, read_fixture
from run import write_json
from run_6a import ORDINAL_LABELS, PLOT_TITLES, WILCOXON_CAPTIONS
from run_bivariate import catalog, save, snapshot
from scenarios import contingency_cases, require
import wilcoxon

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/5-manual"))
try:
    PHASE5 = runpy.run_path(str(ROOT / "scripts/5-manual/ejecutar.py"))
finally:
    sys.path.remove(str(ROOT / "scripts/5-manual"))
SAVED = "Univariate Data Analysis (Categorical Data)"
SPEARMAN = ("Spearman's correlation", "Squared Spearman's ρ")
SKEW = ("Percentile skewness (SP50)", "Percentile skewness (SP80)")
MW = "Mann–Whitney f statistic"
NOMINAL = ("Goodman–Kruskal λ (rows dependent)", "Goodman–Kruskal λ (columns dependent)",
           "Goodman–Kruskal λ (symmetric)", "Goodman–Kruskal τ (rows dependent)",
           "Goodman–Kruskal τ (columns dependent)", "Theil’s U (rows dependent)",
           "Theil’s U (columns dependent)", "Theil’s U (symmetric)")
CONTROL_CASES = {
    "bivnum": SPEARMAN,
    "umw": (MW,),
    "numSummary": (*SKEW, "Box plot", "Geometric standard deviation"),
    "ordSummary": (*SKEW, "Box plot"),
    "bivmix": (*SKEW, "Box plot", "Geometric standard deviation"),
    "discvars": ("Negative binomial",),
}
def write_controls(path, locale):
    # Explicit measure types keep jamovi's CSV inference out of these probes.
    names = ("Mesura À", "Mesura Ç", "Grup català")
    fields = [{"name": name, "id": index, "columnType": "Data", "dataType": "Integer",
               "measureType": "Nominal" if index == 3 else "Continuous", "type": "integer",
               "trimLevels": False} for index, name in enumerate(names, 1)]
    with ZipFile(path, "w") as archive:
        archive.writestr("meta", "Manifest-Version: 1.0\nData-Archive-Version: 1.0.2\n"
                         "jamovi-Archive-Version: 11.0\nCreated-By: saRa 6A fixture\n")
        archive.writestr("metadata.json", json.dumps({
            "document": {"resultsLanguage": locale},
            "dataSet": {"rowCount": 4, "columnCount": len(fields), "fields": fields}
        }, ensure_ascii=False))
        archive.writestr("xdata.json", json.dumps({
            names[2]: {"labels": [[1, "Sèrie A", "1", True, False, False],
                                  [2, "Segona sèrie", "2", True, False, False]]}
        }, ensure_ascii=False))
        archive.writestr("data.bin", struct.pack("<12i", 1, 2, 3, 4, 4, 1, 2, 3, 1, 1, 2, 2))



def translate(messages, language, text):
    if language == "en":
        return text
    value = messages.get(text, [None])[0]
    require(bool(value), f"{language}: missing compiled translation for {text}")
    return value


@contextmanager
def session(module, locale, write, filename, profile, out):
    gui = None
    try:
        with desktop(module, locale, write, filename, profile_parent=profile,
                     logs=out / "desktop") as gui:
            try:
                until(lambda: gui.locale() == locale, "Configured language")
                yield gui
            except Exception as error:
                PHASE5["categorical_timeout"](gui, out, "diagnostico", error)
                raise
    except Exception as error:
        if gui is None:
            PHASE5["categorical_timeout"](None, out, "arranque", error)
        raise


def expand(gui):
    context, _ = gui.options()
    until(lambda: gui.js("document.querySelectorAll('input, select, [role=option]').length", context)
          or None, "Analysis controls")
    gui.js("""[...document.querySelectorAll('button.silky-options-collapse-button[aria-expanded=false]')]
        .forEach(button => button.click())""", context)
    return context


def labels(gui, context, expected, out):
    for index, title in enumerate(expected, 1):
        node = ("[...document.querySelectorAll('label, button[aria-level]')]"
                f".find(e => e.innerText.trim() === {json.dumps(title)} && e.getClientRects().length)")
        until(lambda: gui.js(f"!!({node})", context), f"Visible option: {title}")
        gui.js(f"({node}).scrollIntoView({{block:'center'}})", context)
        gui.js("new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)))", context)
        gui.cdp.screenshot(gui.page, out / f"control-{index:02}.png")
    write_json(out / "controles.json", expected)


def capture(out, gui):
    def record(stage, context, state, targets, **kwargs):
        data = snapshot(gui, out / stage, context, state, targets, stage, **kwargs)
        write_json(out / f"{stage}.json", data)
    return record


def control_case(gui, analysis, tr, out):
    gui.open(analysis)
    context = expand(gui)
    labels(gui, context, [tr(name) for name in CONTROL_CASES[analysis]], out)
    if analysis == "bivnum":
        bivariate.set_control(gui, "label", tr(SPEARMAN[1]), '.querySelector("input").checked', True)
        bivariate.transfer(gui, "Mesura À", 0)
        bivariate.transfer(gui, "Mesura Ç", 1)
        expected = [tr("Spearman's ρ"), tr(SPEARMAN[1])]
    elif analysis == "umw":
        bivariate.set_control(gui, "label", tr(MW), '.querySelector("input").checked', True)
        bivariate.transfer(gui, "Mesura À", 0)
        bivariate.transfer(gui, "Grup català", 1)
        bivariate.set_control(gui, "label", tr("Descriptive statistics"),
                              '.querySelector("input").checked', True)
        expected = [tr(MW)]
    elif analysis == "discvars":
        bivariate.set_control(gui, "label:has(#negbinom)", tr("Negative binomial"), '.querySelector("input").checked', True)
        expected = [tr("Negative Binomial")]
    else:
        return

    def ready(state):
        if analysis == "umw" and not {tr("Mann-Whitney U Test and Effect Sizes"),
                                      tr("Group Descriptives")}.issubset(
                                          table["caption"] for table in state["tables"]):
            return False
        return all(any(text in row for table in state["tables"] for row in table["rows"])
                   for text in expected)

    context, state = gui.settle(ready)
    targets = bivariate.target_state(gui) if analysis != "discvars" else []
    if analysis != "discvars":
        literal = ["Mesura À", "Mesura Ç" if analysis == "bivnum" else "Grup català"]
        require([value for target in targets for value in target["selected"]] == literal,
                "Literal variable labels")
        numbers = [-0.2, 0.04] if analysis == "bivnum" else [1]
        for label, number in zip(expected, numbers, strict=True):
            row, = (row for table in state["tables"] for row in table["rows"] if label in row)
            wilcoxon.numeric(row[row.index(label) + 1].replace(",", "."), number)
    capture(out, gui)("resultados", context, state, targets)


def nominal_case(gui, tr, out):
    case = next(case for case in contingency_cases() if case["analysis"] == "bivcat")
    bivariate.scenario(gui, case, tr, capture(out, gui), acceptance=True)
    opt = expand(gui)
    labels(gui, opt, [tr(name) for name in NOMINAL], out)
    for name in NOMINAL:
        bivariate.set_control(gui, "label", tr(name), '.querySelector("input").checked', True)
    expected = [tr(name) for name in NOMINAL]
    context, state = gui.settle(lambda s: any(
        table["id"] == "ZXJyb3JpbmQ=" and all(any(label in row for row in table["rows"])
                                                for label in expected)
        for table in s["tables"]))
    capture(out, gui)("indices", context, state, bivariate.target_state(gui))


def previous_omv(gui, source, archived, messages, schema, out):
    h = PHASE5
    title = messages.get(SAVED, [SAVED])[0] or SAVED
    context = h["open_categorical"](gui, (title, messages.get("Categorical Data", ["Categorical Data"])[0]))
    expected = archived["state"]["tables"]
    context, state = gui.settle(lambda value: value["tables"] == expected)
    capture(out, gui)("reabierto", context, state, archived["targets"])
    reread = out / "reabierto.omv"
    require(save(gui, reread) == read_fixture(source), "OMV retains data, levels and locale")

    def options(path):
        with ZipFile(path) as archive:
            name, = (n for n in archive.namelist() if n.endswith(" catSummary/analysis"))
            response = schema.FromString(archive.read(name))
            return response.name, response.ns, response.options

    require(options(source) == options(reread), "OMV retains analysis ID and stored options")


def run_case(analysis, locale, module, profile, out, old_omv=None, archived=None, schema=None):
    messages = catalog(module, locale)

    def tr(text):
        value = ORDINAL_LABELS.get(text, text) if analysis == "bivord" else text
        return translate(messages, locale, value)

    if analysis in ("bivcat", "bivord"):
        filename, write = "synthetic.omv", lambda path: make_fixture(path, locale, constant=True)
    elif analysis == "wilcoxT":
        filename, write = "paired.csv", wilcoxon.make_wilcoxon_fixture
    elif analysis == "omv":
        filename, write = "previous.omv", lambda path: shutil.copyfile(old_omv, path)
    else:
        filename, write = "controls.omv", lambda path: write_controls(path, locale)
    with session(module, locale, write, filename, profile, out) as gui:
        if analysis == "bivord":
            case = next(case for case in contingency_cases() if case["analysis"] == analysis)
            bivariate.scenario(gui, case, tr, capture(out, gui), ordinal_association=True,
                               acceptance=True, result_labels=PLOT_TITLES)
        elif analysis == "wilcoxT":
            wilcoxon.scenario(gui, tr, capture(out, gui), acceptance=True, captions=WILCOXON_CAPTIONS)
        elif analysis == "bivcat":
            nominal_case(gui, tr, out)
        elif analysis == "omv":
            previous_omv(gui, old_omv, archived, messages, schema, out)
        else:
            control_case(gui, analysis, tr, out)
