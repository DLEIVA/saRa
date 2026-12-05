"""Ejecutar las cinco comprobaciones GUI de fase 5 y preparar el dossier local."""

import argparse
from contextlib import ExitStack, contextmanager
import fcntl
from io import BytesIO
from html import escape
import json
from pathlib import Path
import runpy
import shutil
import signal
import subprocess
import sys
import tempfile
import time
import traceback
from zipfile import ZipFile

from PIL import Image

REPO = Path(__file__).resolve().parents[2]
GUI = REPO / "tests/gui/e2e"
sys.path.insert(0, str(GUI))

import bivariate
from desktop import CONTROL_STATE, PAINT, TABLES, desktop, element, until
from omv import read_fixture
from preparar import (CAPTURE_BUILDS, CHECKS, COMMIT, GUI2_HASH, JMO_HASH,
                      LANGUAGES, ZIPS, checked, sources)
from run import sha256, terminate, write_json
from run_bivariate import catalog, module_identity, save, snapshot
from scenarios import contingency_cases, require
import wilcoxon

APP = "org.jamovi.jamovi"
RUNNER = "scripts/5-manual/ejecutar.py"
PREVIOUS_5E_RUNNER = "444c246dada485395187079c42e6d6f9b27ad38c417ece8daba2b06c42edacce"
PREVIOUS_5D_RUNNER = "30b74c2a9ed716d4ee7fd4eb89d71920dd93e3ce87bd1de22f04c2bf2624e2f4"


def command(*args):
    return subprocess.check_output(args, cwd=REPO, text=True).strip()


def inventory(folder):
    return {path.relative_to(folder).as_posix(): sha256(path)
            for path in sorted(folder.rglob("*")) if path.is_file()}


@contextmanager
def archive(path, expected):
    require(sha256(path) == expected, f"SHA-256 inesperado en {path.name}")
    with ZipFile(path) as source:
        yield source


def stage_inputs(evidence, work):
    """Use pinned originals for both the fixtures and historical visual evidence."""
    manifest = json.loads(checked(evidence / "GUI-2/manifest.json", GUI2_HASH))
    gui2 = {item["file"]: item["sha256"] for item in manifest["files"]}
    for block, *_ in CHECKS:
        with ExitStack() as stack:
            source = None
            if block in ZIPS:
                name, sha = ZIPS[block]
                source = stack.enter_context(archive(evidence / name, sha))

            def copy(relative, destination):
                raw = (source.read(relative) if source else
                       checked(evidence / "GUI-2" / relative, gui2[relative]))
                destination.parent.mkdir(exist_ok=True, parents=True)
                destination.write_bytes(raw)

            for lang in LANGUAGES:
                fixture, pictures = sources(block, lang)
                copy(fixture, work / "fixtures" / f"{block}-{lang}{Path(fixture).suffix}")
                for index, picture in enumerate(pictures, 1):
                    copy(picture, work / "historico" / f"{block}-{lang}-{index}.png")
            if block == "5D":
                for name in ("scenario.py", "oracle.json"):
                    copy(name, work / block / name)
            if block == "5E":
                for name in ("scenario-retry.py", "fixture.py"):
                    copy("scripts/" + name, work / block / name)
                for theme in ("default", "spss"):
                    for kind in ("reference", "candidate", "diffs"):
                        original = (f"diffs/en-{theme}-primary-01-render.png" if kind == "diffs"
                                    else f"en-{theme}-{kind}/primary-01-render.png")
                        copy("matrix/" + original, work / "historico" / f"Pie-{theme}-{kind}.png")


def open_saved(gui, title):
    context = until(gui.results_context, "Resultados del análisis guardado")
    heading = ("[...document.querySelectorAll('h1,h2,[role=heading]')]"
               f".find(node => node.innerText.trim() === {json.dumps(title)} && "
               "node.getClientRects().length)")
    until(lambda: gui.js(f"!!({heading})", context), title)
    url = gui.js("location.href", context)
    owner = ("[...document.querySelectorAll('iframe')].find("
             f"frame => frame.src === {json.dumps(url)})")
    offset = gui.js(f"(() => {{ const frame = {owner}; const r = frame.getBoundingClientRect();"
                    "return [r.x + frame.clientLeft, r.y + frame.clientTop]; })()")
    gui.cdp.click(gui.page, heading, offset, context=context)
    gui.options()
    return context


CAT_RESULT = '.jmv-results-container[data-analysis-name="catSummary"]'
CAT_OPTIONS = 'iframe#saRa-catSummary'
HEADINGS = """[...document.querySelectorAll('h1,h2,h3,h4,[role=heading]')]
    .filter(node => node.getClientRects().length).map(node => node.innerText.trim())"""


def open_categorical(gui, expected_titles):
    result = element(CAT_RESULT)
    iframe = element(CAT_RESULT + " > iframe.analysis[data-id]")
    until(lambda: gui.js(f"!!({iframe})?.getBoundingClientRect().height"),
          "Contenedor de resultados catSummary")
    if not gui.js(f"({result}).getAttribute('aria-current') === 'true'"):
        # jamovi's result container selects its analysis on Enter.
        gui.js(f"({result}).focus()")
        key = {"key": "Enter", "code": "Enter", "windowsVirtualKeyCode": 13,
               "nativeVirtualKeyCode": 13}
        for action in ("keyDown", "keyUp"):
            gui.cdp.request("Input.dispatchKeyEvent", dict(key, type=action), gui.page)
    until(lambda: gui.js(f"({result}).getAttribute('aria-current') === 'true' && "
                         f"!!({element(CAT_OPTIONS)})?.getClientRects().length"),
          "Selección catSummary y panel saRa-catSummary")
    result_url = gui.js(f"({iframe}).src")

    def results():
        for frame in gui.cdp.frames(gui.page):
            if frame["url"] == result_url:
                context = gui.world(frame)
                if gui.js(TABLES, context):
                    return context
        return None

    context = until(results, "Tablas en el iframe del análisis guardado catSummary")
    until(lambda: any(title in expected_titles for title in gui.js(HEADINGS, context)),
          f"Encabezado localizado de catSummary: {expected_titles}")
    return context


def categorical_timeout(gui, folder, phase, error):
    base = folder / f"{phase}-timeout"
    diagnostic = {"phase": phase, "timeout": str(error), "diagnostic_errors": {}}

    def collect(key, probe):
        try:
            diagnostic[key] = probe()
        except Exception as failure:
            # Failed CDP requests can include transport details. Keep the error type.
            diagnostic["diagnostic_errors"][key] = type(failure).__name__

    if gui is None:
        diagnostic["cdp_available"] = False
    else:
        diagnostic["cdp_available"] = True
        collect("viewport", lambda: gui.cdp.screenshot(gui.page, base.with_suffix(".png")))
        collect("locale", gui.locale)
        collect("analyses", lambda: gui.js("""[...document.querySelectorAll('.jmv-results-container')]
            .map(node => ({name: node.dataset.analysisName,
                id: node.querySelector('iframe.analysis')?.dataset.id,
                current: node.getAttribute('aria-current'),
                label: node.getAttribute('aria-label')}))"""))
        collect("option_frames", lambda: gui.js("""[...document.querySelectorAll('iframe.silky-options-control')]
            .map(node => ({id: node.id, visible: !!node.getClientRects().length}))"""))
        frame_details = []

        def collect_frames():
            for frame in gui.cdp.frames(gui.page):
                entry = {"id": frame["id"], "parent": frame.get("parentId")}
                frame_details.append(entry)
                try:
                    context = gui.world(frame)
                    entry.update(titles=gui.js(HEADINGS, context), tables=gui.js(TABLES, context),
                                 controls=gui.js(CONTROL_STATE, context))
                    entry["errors"] = gui.js("""[...document.querySelectorAll(
                        '[role=alert], .jmv-results-error-message, .jmv-results-error-placement')]
                        .filter(node => node.getClientRects().length)
                        .map(node => node.innerText.trim()).filter(Boolean)""", context)
                except Exception as failure:
                    entry["error"] = type(failure).__name__

        collect("frame_scan", collect_frames)
        diagnostic["frames"] = frame_details
    write_json(base.with_suffix(".json"), diagnostic)


def record(output, stage, gui, context, state, targets, **kwargs):
    data = snapshot(gui, output / stage, context, state, targets, stage, **kwargs)
    write_json(output / f"{stage}.json", data)
    return data


def distribution(gui, output, messages, helpers):
    h = helpers
    context = open_saved(gui, h["tr"](messages, "Continuous Distributions"))
    h["open_sections"](gui)
    before_context, before = h["settle_family"](gui, "tdist", messages)
    require(before_context == context, "Análisis t guardado activo")
    require(h["state_values"](gui)["tdist"] == "1", "Grados de libertad iniciales")
    plots = h["PLOTS"]
    original = [h["plot_image"](gui, context, name, None) for name in plots]
    record(output, "t-inicial", gui, context, before, h["state_values"](gui), images=original)
    h["edit"](gui, "tdist", -1)
    localized = h["tr"](messages, h["NEGATIVE"])
    last, since = None, 0

    def observe_rejection():
        state = gui.state(context)
        active = gui.js("""[...document.querySelectorAll('.jmv-results-image-image')]
            .filter(node => node.style.backgroundImage.startsWith('url('))
            .map(node => node.dataset.address ?? null)""", context)
        uncleared = [
            {"table": table["id"], "row": r, "column": c, "value": cell}
            for table in state["tables"] for r, row in enumerate(table["rows"])
            for c, cell in enumerate(row) if cell not in ("", ".")
        ]
        return {
            "state": state,
            "expected_message": localized,
            "checks": {
                "localized_message": localized in state["errors"],
                "cells_cleared": not uncleared,
                "no_active_graphics": not active,
            },
            "uncleared_cells": uncleared,
            "active_graphic_addresses": active,
        }

    def rejected():
        nonlocal last, since
        observed = observe_rejection()
        if observed != last:
            last, since = observed, time.monotonic()
        if all(observed["checks"].values()) and time.monotonic() - since > 1:
            return observed["state"]
        return None

    try:
        invalid = until(rejected, "Rechazo localizado y limpieza de resultados t")
        record(output, "t-invalida", gui, context, invalid, h["state_values"](gui))
    except TimeoutError as error:
        diagnostic = observe_rejection()
        diagnostic["timeout"] = str(error)
        diagnostic["paint_ready"] = gui.js(PAINT, context)
        diagnostic["fields"] = h["state_values"](gui)
        write_json(output / "t-invalida-timeout.json", diagnostic)
        gui.cdp.screenshot(gui.page, output / "t-invalida-timeout.png")
        conditions = ", ".join(f"{key}={value}" for key, value in diagnostic["checks"].items())
        raise TimeoutError(f"{error} ({conditions}, paint_ready={diagnostic['paint_ready']})") from error
    h["edit"](gui, "tdist", 1)
    until(lambda: not gui.state(context)["errors"], "Retirada del rechazo")
    context, state = h["settle_family"](gui, "tdist", messages)
    require(state["tables"] == before["tables"], "Tablas t recuperadas")
    repaired = [h["plot_image"](gui, context, name, None) for name in plots]
    for (_, _, a), (_, _, b) in zip(original, repaired, strict=True):
        with Image.open(BytesIO(a)) as left, Image.open(BytesIO(b)) as right:
            require(left.size == right.size and
                    left.convert("RGBA").tobytes() == right.convert("RGBA").tobytes(),
                    "Imagen t recuperada")
    record(output, "t-recuperada", gui, context, state, h["state_values"](gui), images=repaired)


def categorical(session, output, messages, helpers, schema):
    h = helpers
    primary, secondary, empty = (h[key] for key in ("PRIMARY", "SECONDARY", "EMPTY"))
    selection = [secondary, empty, primary]  # Order in the archived saved OMV.
    titles = tuple(h["tr"](messages, title) for title in (
        "Univariate Data Analysis (Categorical Data)", "Categorical Data"))
    saved = output / "guardado.omv"

    def capture(gui, stage, names, previous=None):
        data, images = h["records"](gui, output, stage, names, messages, previous)
        write_json(output / f"{stage}.json", data)
        return data, images

    def expanded_modes(gui, expected):
        options, _ = gui.options()
        gui.js("""[...document.querySelectorAll('button.silky-options-collapse-button')]
            .filter(button => button.getAttribute('aria-expanded') === 'false')
            .forEach(button => button.click())""", options)
        until(lambda: gui.js("""[...document.querySelectorAll('select.silky-option-combo-input')]
            .map(select => select.selectedIndex)""", options) == expected,
            f"Modos Lollipop y barras {expected}")

    with session("5E") as gui:
        context = open_categorical(gui, titles)
        expanded_modes(gui, [1, 1])
        _, baseline = capture(gui, "relativas", selection)
        previous = {key: value for key, value in h["source_map"](gui, context).items()
                    if key.endswith("/bar")}
        h["select_mode"](gui, 1, False)
        expanded_modes(gui, [1, 0])
        _, bars = capture(gui, "barras-absolutas", selection, previous)
        h["check_frequency_transition"](baseline, bars, "bar", [primary, secondary])
        previous = {key: value for key, value in h["source_map"](gui, context).items()
                    if key.endswith("/lolli")}
        h["select_mode"](gui, 0, False)
        expanded_modes(gui, [0, 0])
        _, absolute = capture(gui, "ambas-absolutas", selection, previous)
        h["check_frequency_transition"](bars, absolute, "lolli", [primary, secondary])
        h["transfer"](gui, primary, remove=True)
        capture(gui, "retirada", selection[:-1])
        h["transfer"](gui, primary)
        restored, images = capture(gui, "repuesta", selection)
        for key in absolute:
            if not key.endswith("/pie"):
                require(h["pixel_equal"](absolute[key], images[key]), f"Gráfico repuesto {key}")
        original = read_fixture(gui.fixture_path)
        require(save(gui, saved) == original, "Datos del OMV guardado")
        before = h["options_payload"](saved, schema)
        stored = dict(zip(before.options.names, before.options.options, strict=True))
        require([option.s for option in stored["vars"].c.options] == selection,
                "Selección y orden guardados")
        require(all(stored[name].s == "absolutefreq" for name in ("f2p.bar", "f2p.lolli")),
                "Ambos modos absolutos guardados")

    with session("5E", saved, "reapertura") as gui:
        open_categorical(gui, titles)
        expanded_modes(gui, [0, 0])
        reopened, resources = capture(gui, "reabierta", selection)
        require(reopened["state"]["tables"] == restored["state"]["tables"], "Tablas tras reapertura")
        for key in images:
            if not key.endswith("/pie"):
                require(h["pixel_equal"](images[key], resources[key]), f"Gráfico reabierto {key}")
        reopened_file = output / "reabierto.omv"
        require(save(gui, reopened_file) == original, "Datos del OMV reabierto")
        after = h["options_payload"](reopened_file, schema)
        indices = [before.index, after.index]
        for message in (before, after):
            message.ClearField("index")
        require(before == after, "Análisis persistido, salvo índice transitorio")
        write_json(output / "persistencia.json", {"indices": indices})


def execute(block, folder, module, locale, inputs, profile):
    messages = catalog(module, locale)

    def tr(key):
        return messages.get(key, [key])[0] or key

    @contextmanager
    def session(case, source=None, label=None):
        path = source or inputs / "fixtures" / f"{case}-{locale}.{('csv' if case == '5C' else 'omv')}"
        gui = None
        try:
            with desktop(module, locale, lambda p: shutil.copyfile(path, p), path.name,
                         profile_parent=profile, logs=folder / (label or case)) as gui:
                try:
                    until(lambda: gui.locale() == locale, "Idioma de la sesión")
                    yield gui
                except TimeoutError as error:
                    if case == "5E":
                        categorical_timeout(gui, folder, label or "apertura", error)
                    raise
        except TimeoutError as error:
            if gui is None and case == "5E":
                categorical_timeout(None, folder, label or "apertura", error)
            raise

    def capture(gui, prefix=""):
        def save_capture(stage, context, state, targets, **kwargs):
            record(folder, prefix + stage, gui, context, state, targets,
                   tile_tables=stage in ("both", "constant", "restored"), **kwargs)
        return save_capture

    if block in ("5A", "5B"):
        for case in contingency_cases():
            analysis = case["analysis"]
            if block == "5A" or analysis == "bivord":
                with session(block, label=analysis) as gui:
                    bivariate.scenario(gui, case, tr, capture(gui, analysis + "-"),
                                       ordinal_association=block == "5B", acceptance=True)
    elif block == "5C":
        with session(block) as gui:
            wilcoxon.scenario(gui, tr, capture(gui), acceptance=True)
    elif block == "5D":
        helpers = runpy.run_path(str(inputs / block / "scenario.py"))
        with session(block) as gui:
            distribution(gui, folder, messages, helpers)
    else:
        location = Path(command("flatpak", "info", "--show-location", APP))
        schema, = (location / "files/lib").glob("python*/site-packages/jamovi/server/jamovi_pb2.py")
        sys.path[:0] = [str(schema.parent), str(inputs / block)]
        try:
            from jamovi_pb2 import AnalysisResponse
            helpers = runpy.run_path(str(inputs / block / "scenario-retry.py"))
            categorical(session, folder, messages, helpers, AnalysisResponse)
        finally:
            del sys.path[:2]


def dossier(output, locale, records):
    summary = [f"# Fase 5 · {COMMIT[:7]} · {locale.upper()}", "",
               "| Comprobación | Resultado automatizado | Evidencia |",
               "| --- | --- | --- |"]
    sections = []
    for block, title, _, expected, difference in CHECKS:
        result = records.get(block, {})
        status = result.get("status", "PENDIENTE")
        attempt = result.get("attempt")
        summary.append(f"| {block}-M | {status} | {attempt or 'Pendiente'} |")
        images = []

        def picture(path, caption):
            if path.is_file():
                relative = escape(path.relative_to(output).as_posix(), quote=True)
                images.append(f'<figure><a href="{relative}"><img src="{relative}" loading="lazy" '
                              f'alt="{escape(caption, quote=True)}"></a>'
                              f'<figcaption>{escape(caption)}</figcaption></figure>')

        if attempt:
            folder = output / attempt
            patterns = {
                "5A": ("*-removed.png", "*-restored-table-01.png"),
                "5B": ("*-constant-table-02.png", "*-restored-table-01.png", "*-x*-render.png"),
                "5C": ("removed.png", "one-render.png", "restored-table-01.png", "restored-render.png"),
                "5D": ("t-invalida.png", "t-invalida-timeout.png", "t-recuperada-01-render.png"),
                "5E": ("barras-absolutas-05-render.png", "ambas-absolutas-03-render.png",
                       "retirada.png", "reabierta.png", "reabierta-01-render.png", "*-timeout.png"),
            }
            for pattern in patterns[block]:
                for path in sorted(folder.glob(pattern)):
                    picture(path, f"{COMMIT[:7]} {locale.upper()} · {path.stem}")
        current = "".join(images)
        images.clear()
        for lang in LANGUAGES:
            for index in (1, 2):
                picture(output / "historico" / f"{block}-{lang}-{index}.png",
                        f"{lang.upper()} · {CAPTURE_BUILDS[block]} · {index}")
        if block == "5E":
            for theme in ("default", "spss"):
                for kind, label in (("reference", "Referencia"), ("candidate", "Candidato"),
                                    ("diffs", "Mapa de diferencias")):
                    picture(output / "historico" / f"Pie-{theme}-{kind}.png", f"{theme} · {label}")
        sections.append(f"<section><h2>{block} · {escape(title)} · {status}</h2>"
                        f"<p>{escape(expected)}</p>"
                        f"<p>{escape(result.get('diagnostic', ''))}</p>"
                        f'<div class="grid">{current}</div>'
                        f"<h3>Evidencia visual archivada EN/ES/CA</h3><p>{escape(difference)}</p>"
                        f'<div class="grid">{"".join(images)}</div></section>')

    passed = sum(r["status"] == "PASS" for r in records.values())
    failed = sum(r["status"] == "FAIL" for r in records.values())
    total = f"{passed} PASS · {failed} FAIL · {len(CHECKS) - passed - failed} pendientes"
    summary += ["", total, "", "Inspección visual y aceptación definitiva pendientes del mantenedor.",
                "", "[Dossier visual](Dossier.html)"]
    (output / "RESUMEN.md").write_text("\n".join(summary) + "\n", encoding="utf-8")
    (output / "Dossier.html").write_text(
        '<!doctype html><html lang="es"><meta charset="utf-8"><title>Aceptación de fase 5</title>'
        '<style>body{font:16px system-ui;margin:2rem auto;max-width:1180px;padding:0 1rem}'
        '.grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(280px,1fr));gap:1rem}'
        'img{width:100%;height:auto}figure{margin:0}section{border-top:1px solid #bbb;margin-top:2rem}'
        '@media print{figure{break-inside:avoid}}</style>'
        f'<h1>Fase 5 · {COMMIT[:7]} · {locale.upper()}</h1><p>{total}</p>'
        '<p>Valora la legibilidad, la localización y la presentación. Abre las imágenes para verlas '
        'a tamaño completo. La aceptación definitiva corresponde al mantenedor.</p>'
        + "".join(sections), encoding="utf-8")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    root = Path.home() / "Dropbox/saRa_GUI_Validation"
    parser.add_argument("--evidencias", type=Path, default=root)
    parser.add_argument("--jmo", type=Path, help="Por defecto, usa el JMO del kit archivado")
    parser.add_argument("--modulo", type=Path, default=Path.home() / ".jamovi/modules/saRa")
    parser.add_argument("--idioma", choices=LANGUAGES, default="es")
    parser.add_argument("--salida", type=Path, required=True)
    parser.add_argument("--preparar", action="store_true", help="Verifica entradas y genera dossier sin abrir jamovi")
    args = parser.parse_args()
    output = args.salida.resolve()
    evidence = args.evidencias.resolve()
    require(not output.is_relative_to(REPO), "La salida debe quedar fuera del checkout")
    protected = [evidence / "aceptacion-fase-5", evidence / "5F-local", evidence / "GUI-2",
                 *(evidence / name for name in ("5B", "5C", "GUI-0", "GUI-1")), args.modulo.resolve()]
    require(output != evidence and not any(output.is_relative_to(p) for p in protected),
            "Usa una carpeta de salida separada de las evidencias originales y módulos")
    output.mkdir(mode=0o700, parents=True, exist_ok=True)
    with (output / ".lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        return run_local(args, output, evidence)


def run_local(args, output, evidence):
    jmo = args.jmo or evidence / "aceptacion-fase-5/saRa-b2cc623.jmo"
    require(sha256(jmo) == JMO_HASH, "El JMO debe ser el candidato acumulado verificado")
    module = args.modulo.resolve()
    build = module_identity(module, jmo)
    require(build["build"] == COMMIT, "Build b2cc623 instalado")
    changed = command("git", "diff", "--name-only", COMMIT, "--", "R", "jamovi",
                      "DESCRIPTION", "NAMESPACE", "data", "inst")
    require(not changed, f"Diferencias funcionales con el candidato: {changed}")
    require(not command("git", "ls-files", "--others", "--exclude-standard", "--",
                        "R", "jamovi", "data", "inst"), "Archivos funcionales sin seguimiento")
    metadata = command("env", "LC_ALL=C", "flatpak", "info", APP)
    version, = (line.split(":", 1)[1].strip() for line in metadata.splitlines()
                if line.strip().startswith("Version:"))
    identity = {
        "build": build, "locale": args.idioma, "theme": "default",
        "flatpak": command("flatpak", "info", "--show-commit", APP),
        "flatpak_version_metadata": version,
        "python": sys.version,
        "git_head": command("git", "rev-parse", "HEAD"),
        "git_branch": command("git", "branch", "--show-current"),
        "scripts": {**inventory_source(GUI), **inventory_source(Path(__file__).parent)},
        "archive_hashes": {"GUI-2": GUI2_HASH, **{key: sha for key, (_, sha) in ZIPS.items()}},
    }
    with tempfile.TemporaryDirectory(prefix="sara-aceptacion-") as directory:
        inputs = Path(directory)
        stage_inputs(evidence, inputs)
        identity["inputs"] = inventory(inputs)
        historical = output / "historico"
        historical.mkdir(exist_ok=True)
        for path in (inputs / "historico").iterdir():
            destination = historical / path.name
            if destination.exists():
                require(sha256(destination) == sha256(path), f"Captura archivada modificada: {path.name}")
            else:
                shutil.copyfile(path, destination)
        report = output / "resultados.json"
        records = json.loads(report.read_text()) if report.exists() else {}
        for result in records.values():
            if result["status"] == "PASS":
                require(inventory(output / result["attempt"]) == result["files"],
                        f"Checkpoint alterado: {result['attempt']}")
        verify_run_identity(output, identity, records)
        dossier(output, args.idioma, records)
        if args.preparar:
            print(f"Entradas verificadas · {output / 'Dossier.html'}", flush=True)
            return 0
        profile = Path.home() / ".local/share/saRa-validation"
        profile.mkdir(mode=0o700, parents=True, exist_ok=True)
        for block, *_ in CHECKS:
            if records.get(block, {}).get("status") == "PASS":
                print(f"{block}-M PASS (checkpoint verificado)", flush=True)
                continue
            folder = Path(tempfile.mkdtemp(prefix=block + "-", dir=output))
            status = {"attempt": folder.name}
            print(f"{block}-M · {folder.name}", flush=True)
            try:
                execute(block, folder, module, args.idioma, inputs, profile)
                status["status"] = "PASS"
            except Exception as error:
                (folder / "error.txt").write_text(traceback.format_exc(), encoding="utf-8")
                status.update(status="FAIL", diagnostic=f"{type(error).__name__}: {error}")
            status["files"] = inventory(folder)
            records[block] = status
            pending = report.with_suffix(".tmp")
            write_json(pending, records)
            pending.replace(report)
            dossier(output, args.idioma, records)
            print(f"{block}-M {status['status']} {status.get('diagnostic', '')}", flush=True)
            if status["status"] == "FAIL":
                return 1
        print(output / "Dossier.html", flush=True)
        return 0


def verify_run_identity(output, identity, records):
    source = output / "identidad.json"
    if not source.exists():
        require(not records, "Falta la identidad original de los checkpoints")
        write_json(source, identity)
        return
    original = json.loads(source.read_text())
    if original == identity:
        return
    migration = output / "identidad-reanudacion-5D.json"
    previous = {**identity, "scripts": {**identity["scripts"], RUNNER: PREVIOUS_5D_RUNNER}}
    require(original == previous, "La identidad de entrada cambió. Elige otra carpeta de salida")
    if migration.exists():
        recorded = json.loads(migration.read_text())
        if recorded == identity:
            return
        previous_5e = {**identity, "scripts": {**identity["scripts"], RUNNER: PREVIOUS_5E_RUNNER}}
        require(recorded == previous_5e,
                "La identidad de reanudación cambió. Elige otra carpeta de salida")
        resume_5e = output / "identidad-reanudacion-5E.json"
        if resume_5e.exists():
            require(json.loads(resume_5e.read_text()) == identity,
                    "La identidad de reanudación 5E cambió. Elige otra carpeta de salida")
            return
        require(all(records.get(block, {}).get("status") == "PASS"
                    for block in ("5A", "5B", "5C", "5D"))
                and records.get("5E", {}).get("status") == "FAIL",
                "La reanudación 5E requiere los PASS de 5A–5D y el fallo registrado de 5E")
        migration = resume_5e
    else:
        require(all(records.get(block, {}).get("status") == "PASS" for block in ("5A", "5B", "5C"))
                and records.get("5D", {}).get("status") == "FAIL" and "5E" not in records,
                "La reanudación 5D requiere los PASS de 5A–5C y el fallo registrado de 5D")
    pending = migration.with_suffix(".tmp")
    write_json(pending, identity)
    pending.replace(migration)


def inventory_source(directory):
    return {path.relative_to(REPO).as_posix(): sha256(path)
            for path in sorted(directory.iterdir()) if path.suffix in (".py", ".sh", ".json")}


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, terminate)
    raise SystemExit(main())
