"""Reopen Windows OMVs and recalculate in the isolated Linux jamovi desktop."""

import argparse
import base64
import fcntl
import importlib.util
import json
import math
from pathlib import Path
import shutil
import struct
import subprocess
import sys
import tempfile
from zipfile import ZipFile

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests/gui/e2e"))
from bivariate import set_control, transfer
from desktop import desktop, until
from run import sha256, write_json
from run_bivariate import save

APP = "org.jamovi.jamovi"
LINUX_JMO = "af08210d5dadd80e9f83f42555447bc7bf4be23dbe3ca8230abb7d50c1053cd8"
PILOT = "Nuevo_EN_Windows.omv"
SUPERIORITY_LABEL = {"en": "Probability of superiority", "es": "Probabilidad de superioridad",
                     "ca": "Probabilitat de superioritat"}
CASES = {f"{kind}_{locale}_Windows.omv" for kind in ("Nuevo", "Integral")
         for locale in ("CA", "EN", "ES")} | {"Filtros_Pesos_ES_Windows.omv"}
# Close to double precision and consistent with the earlier phase 5F check.
ABS_TOL = REL_TOL = 1e-14


def schema(deployment):
    path, = deployment.glob("files/lib/python*/site-packages/jamovi/server/jamovi_pb2.py")
    spec = importlib.util.spec_from_file_location("jamovi_pb2", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def elements(result, path=()):
    path = (*path, result.name)
    yield path, result
    for kind in ("group", "array"):
        if result.HasField(kind):
            for index, child in enumerate(getattr(result, kind).elements):
                yield from elements(child, (*path, index))


def cells(result):
    for path, result in elements(result):
        if not result.HasField("table"):
            continue
        for column in result.table.columns:
            for index, cell in enumerate(column.cells):
                kind = cell.WhichOneof("cellType")
                if kind in ("d", "i", "o"):
                    value = getattr(cell, kind)
                    yield (*path, column.name, index), column.type, kind, (
                        str(value) if kind == "d" and not math.isfinite(value) else value)


def messages(analysis):
    result = {}
    if analysis.HasField("error"):
        result[("analysis",)] = (analysis.error.message, analysis.error.cause)
    if analysis.stacktrace:
        result[("stacktrace",)] = analysis.stacktrace
    for path, element in elements(analysis.results):
        if element.HasField("error"):
            result[(*path, "error")] = (element.error.message, element.error.cause)
        if element.HasField("notice"):
            result[(*path, "notice")] = (element.notice.type, element.notice.content)
        if element.HasField("table"):
            for index, note in enumerate(element.table.notes):
                result[(*path, "note", index)] = (note.key, note.note)
            for column in element.table.columns:
                for index, cell in enumerate(column.cells):
                    if cell.footnotes:
                        result[(*path, "footnote", column.name, index)] = list(cell.footnotes)
    return result


def close_real(first, second):
    return math.isclose(first, second, abs_tol=ABS_TOL, rel_tol=REL_TOL)


def equivalent_cell(before, after):
    if before == after:
        return True
    if before is None or after is None:
        return False
    return (before[:2] == after[:2] == ("number", "d")
            and isinstance(before[2], float) and isinstance(after[2], float)
            and close_real(before[2], after[2]))


def differences(before, after, equivalent):
    for path in dict.fromkeys((*before, *after)):
        first, second = before.get(path), after.get(path)
        if first != second:
            yield {"ubicacion": path, "original": first, "recalculado": second,
                   "equivalente": equivalent(first, second)}


def snapshot(path, pb):
    with ZipFile(path) as archive:
        metadata = json.loads(archive.read("metadata.json"))
        data = {
            "metadata": metadata,
            "levels": json.loads(archive.read("xdata.json")),
            "binary": {name: archive.read(name) for name in ("data.bin", "strings.bin")
                       if name in archive.namelist()},
        }
        analyses = [pb.AnalysisResponse.FromString(archive.read(name))
                    for name in archive.namelist() if name.endswith("/analysis")]
    return data, [analysis for analysis in analyses if analysis.name != "empty"]


def check(condition, message):
    if not condition:
        raise RuntimeError(message)


def wait_recalculation(gui, pb, expected):
    completed = set()

    def observe(event):
        if event["method"] != "Network.webSocketFrameReceived":
            return
        response = event["params"]["response"]
        if response["opcode"] != 2:
            return
        message = pb.ComsMessage.FromString(base64.b64decode(response["payloadData"]))
        if message.payloadType != "AnalysisResponse":
            return
        analysis = pb.AnalysisResponse.FromString(message.payload)
        if analysis.analysisId not in expected:
            return
        check(analysis.status != pb.ANALYSIS_ERROR and not analysis.error.message,
              f"Error al recalcular {analysis.name}: {analysis.error.message}")
        if analysis.status == pb.ANALYSIS_COMPLETE and analysis.final:
            completed.add(analysis.analysisId)

    gui.cdp.on_event = observe
    try:
        gui.cdp.request("Network.enable", session=gui.page)
        for action in ("keyDown", "keyUp"):
            gui.cdp.request("Input.dispatchKeyEvent", {
                "type": action, "key": "F9", "code": "F9", "windowsVirtualKeyCode": 120,
            }, gui.page)

        def finished():
            gui.js("document.readyState")
            return completed == expected

        until(finished, "F9 sin confirmación completa de recálculo", timeout=120)
    finally:
        gui.cdp.on_event = None


def superiority_reference(data):
    dataset = data["metadata"]["dataSet"]
    binary = data["binary"]["data.bin"]
    columns = {}
    offset = 0
    for field in dataset["fields"]:
        kind = "d" if field["dataType"] == "Decimal" else "i"
        layout = struct.Struct(f"<{dataset['rowCount']}{kind}")
        columns[field["name"]] = layout.unpack_from(binary, offset)
        offset += layout.size
    check(offset == len(binary), "Formato inesperado de data.bin")
    filters = [columns[f["name"]] for f in dataset["fields"]
               if f["columnType"] == "Filter" and f["active"]]
    groups = [level[0] for level in data["levels"]["Grupo"]["labels"]]
    check(len(groups) == 2, "Grupo no tiene dos niveles")
    reference = {}
    for name in ("X", "Y"):
        weights = columns[dataset["weights"]] if dataset["weights"] else [1] * dataset["rowCount"]
        first, second = ([value for index, (value, label) in
                          enumerate(zip(columns[name], columns["Grupo"]))
                          if label == group and math.isfinite(value)
                          and all(f[index] == 1 for f in filters)
                          for _ in range(weights[index])]
                         for group in groups)
        # Same independent pairwise definition as test-mann-whitney-superiority.R.
        reference[name] = sum((x > y) + .5 * (x == y) for x in first for y in second
                              ) / (len(first) * len(second))
    return reference


def superiority_values(analysis):
    for element in analysis.results.group.elements:
        if element.name == "mwutest":
            columns = {column.name: column.cells for column in element.table.columns}
            return {name.s: value.d for name, value in
                    zip(columns.get("var[pSup]", ()), columns.get("stat[pSup]", ()))
                    if value.WhichOneof("cellType") == "d"}
    return {}


def check_superiority(gui, data, analyses, attempt, pb):
    expected = superiority_reference(data)
    gui.open("umw")
    context, _ = gui.options()
    until(lambda: gui.js("!!document.querySelector('.silky-variable-supplier')", context),
          "Selector de variables de Mann–Whitney")
    transfer(gui, "X", 0)
    transfer(gui, "Y", 0)
    transfer(gui, "Grupo", 1)
    labels = set(SUPERIORITY_LABEL.values())
    label = until(lambda: gui.js(
        "[...document.querySelectorAll('label')].map(e => e.innerText.trim())"
        f".find(text => {json.dumps(sorted(labels))}.includes(text))", context),
        "Etiqueta de superioridad")
    existing = {a.analysisId for a in analyses}
    set_control(gui, "label", label, '.querySelector("input").checked', True)
    gui.settle(lambda state: any(
        {"X", "Y"}.issubset(values) and bool(labels & values)
        for values in ({value for row in table["rows"] for value in row}
                       for table in state["tables"])
    ))
    probe = attempt / "superioridad.omv"
    saved_data, saved = save(gui, probe, lambda path: snapshot(path, pb))
    analysis, = [a for a in saved if a.name == "umw" and a.analysisId not in existing]
    observed = superiority_values(analysis)
    write_json(attempt / "superioridad.json", {
        "esperado": expected, "obtenido": observed, "mensajes": list(messages(analysis).items())
    })
    check(saved_data == data, "La prueba de superioridad cambió el conjunto de datos")
    check(observed.keys() == expected.keys()
          and all(close_real(observed[name], value) for name, value in expected.items()),
          "Probabilidad de superioridad distinta para X o Y")


def recalculate(source, module, profile, attempt, pb, data, original, *,
                launch=desktop, compare_output=None, suffix="_Retorno_Linux"):
    locale = data["metadata"]["document"]["resultsLanguage"]
    targets = {a.analysisId for a in original if a.ns == "saRa"}
    check(targets, "El OMV no contiene análisis saRa")
    returned = attempt / f"{source.stem.removesuffix('_Windows')}{suffix}.omv"
    with launch(module, locale, lambda path: shutil.copyfile(source, path),
                source.name, profile_parent=profile, logs=attempt / "desktop") as gui:
        until(gui.results_context, "No aparecen resultados del OMV")
        wait_recalculation(gui, pb, targets)
        output_data, output = save(gui, returned, lambda path: snapshot(path, pb))
    (compare_output or compare)(data, original, output_data, output, attempt)


def compare(original_data, original, output_data, output, attempt, *,
            cell_equivalence=None, message_equivalence=None):
    before = [(a.analysisId, a.ns, a.name, a.options) for a in original]
    after = [(a.analysisId, a.ns, a.name, a.options) for a in output]
    original_by_id = {a.analysisId: a for a in original}
    output_by_id = {a.analysisId: a for a in output}
    numeric = []
    notes = []
    for ident in original_by_id.keys() & output_by_id.keys():
        a, b = original_by_id[ident], output_by_id[ident]
        key = (ident, a.ns, a.name)
        first, second = ({(*key, *path): (kind, encoding, value)
                          for path, kind, encoding, value in cells(analysis.results)}
                         for analysis in (a, b))
        for delta in differences(first, second, equivalent_cell):
            if cell_equivalence is not None and not delta["equivalente"]:
                delta["reparacion_verificada"] = cell_equivalence(delta)
            numeric.append(delta)
        first, second = ({(*key, *path): message for path, message in messages(analysis).items()}
                         for analysis in (a, b))
        for delta in differences(first, second, lambda x, y: x == y):
            if message_equivalence is not None:
                delta["reparacion_verificada"] = message_equivalence(delta)
            notes.append(delta)
    integrity = {key: original_data[key] == output_data[key] for key in original_data}
    write_json(attempt / "comparacion.json", {
        "original": [{"id": a.analysisId, "name": a.name,
                      "cells": list(cells(a.results)), "mensajes": list(messages(a).items())}
                     for a in original],
        "recalculado": [{"id": a.analysisId, "name": a.name,
                         "cells": list(cells(a.results)), "mensajes": list(messages(a).items())}
                        for a in output],
        "integridad": integrity,
        "analisis_y_opciones": before == after,
        "tolerancia": {"absoluta": ABS_TOL, "relativa": REL_TOL},
        "diferencias_celdas": numeric,
        "diferencias_mensajes": notes,
    })
    check(all(integrity.values()) and before == after, "Integridad, análisis u opciones distintos")
    failures = sum(not (difference["equivalente"] or difference.get("reparacion_verificada"))
                   for difference in numeric)
    message_failures = sum(not (difference["equivalente"] or difference.get("reparacion_verificada"))
                           for difference in notes)
    check(not failures and not message_failures,
          f"Celdas no equivalentes: {failures}; mensajes distintos: {message_failures}")


def write_probe_input(source, destination):
    """Keep the original data members and omit previously saved results."""
    with ZipFile(source) as original, ZipFile(destination, "w") as probe:
        for name in ("meta", "metadata.json", "xdata.json", "data.bin", "strings.bin"):
            if name in original.namelist():
                probe.writestr(original.getinfo(name), original.read(name))


def validate(source, module, profile, attempt, pb):
    data, original = snapshot(source, pb)
    locale = data["metadata"]["document"]["resultsLanguage"]
    steps = {}
    try:
        recalculate(source, module, profile, attempt, pb, data, original)
        steps["intercambio"] = {"status": "PASS"}
    except Exception as error:
        steps["intercambio"] = {"status": "FAIL", "error": str(error)}
    try:
        with desktop(module, locale, lambda path: write_probe_input(source, path),
                     source.name, profile_parent=profile, logs=attempt / "superioridad") as gui:
            check_superiority(gui, data, (), attempt, pb)
        steps["superioridad"] = {"status": "PASS"}
    except Exception as error:
        steps["superioridad"] = {"status": "FAIL", "error": str(error)}
    return steps


def run_cases(cases, output, identity, execute):
    report_path = output / "RESUMEN.json"
    summary = (json.loads(report_path.read_text()) if report_path.exists()
               else {name: {"status": "PENDING"} for name in sorted(CASES)})
    current = {key: value for key, value in identity.items() if key != "head"}
    for record in summary.values():
        if "identity" in record:
            previous = {key: value for key, value in record["identity"].items() if key != "head"}
            check(previous == current, "Identidad de ejecución distinta. Usar una salida nueva")
    for name in sorted(CASES):
        checkpoint = output / name / "PASS.json"
        if checkpoint.is_file():
            try:
                record = json.loads(checkpoint.read_text())
                recorded = {key: value for key, value in record["identity"].items() if key != "head"}
                check(recorded == current and all(
                    sha256(output / artifact) == digest
                    for artifact, digest in record["artefactos"].items()), f"Checkpoint inválido: {name}")
                summary[name] = record
            except (OSError, ValueError, KeyError, RuntimeError) as error:
                summary[name] = {"status": "FAIL", "error": str(error)}

    def report():
        with tempfile.NamedTemporaryFile(dir=output, prefix=".resumen-", delete=False) as file:
            path = Path(file.name)
        write_json(path, summary)
        path.replace(report_path)

    report()
    for name in cases:
        if summary[name]["status"] == "PASS" or (output / name / "PASS.json").exists():
            continue
        folder = output / name
        folder.mkdir(exist_ok=True)
        attempt = Path(tempfile.mkdtemp(prefix="intento-", dir=folder))
        try:
            steps = execute(name, attempt)
        except Exception as error:
            steps = {"intercambio": {"status": "FAIL", "error": str(error)},
                     "superioridad": {"status": "PENDING"}}
        status = "PASS" if all(step["status"] == "PASS" for step in steps.values()) else "FAIL"
        returned = attempt / name.replace("_Windows", "_Retorno_Linux")
        artifacts = {str(path.relative_to(output)): sha256(path)
                     for path in sorted(attempt.iterdir()) if path.is_file()}
        record = {"identity": identity, "status": status, "comprobaciones": steps,
                  "artefactos": artifacts,
                  "copia": str(returned.relative_to(output)) if returned.is_file() else None,
                  "clasificacion_copia": ("retorno" if status == "PASS" else "diagnostico")
                  if returned.is_file() else None}
        write_json(attempt / f"{status}.json", record)
        if status == "PASS":
            write_json(folder / "PASS.json", record)
        summary[name] = record
        report()
        print(f"{status} {name}", flush=True)
    return int(any(record["status"] == "FAIL" for record in summary.values()))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--entradas", type=Path, required=True)
    parser.add_argument("--jmo", type=Path, required=True)
    parser.add_argument("--salida", type=Path, required=True)
    parser.add_argument("--perfil", type=Path, default=Path.home() / ".local/share/saRa-validation")
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--restantes", action="store_true")
    mode.add_argument("--lote", action="store_true", help="Ejecutar los siete casos")
    mode.add_argument("--caso", action="append", choices=sorted(CASES),
                      help="Ejecutar únicamente los OMV seleccionados")
    args = parser.parse_args()
    check(not args.salida.resolve().is_relative_to(ROOT), "Salida dentro del checkout")
    check(sha256(args.jmo) == LINUX_JMO, "SHA-256 del JMO Linux incorrecto")
    sums = {}
    for line in (args.entradas / "SHA256SUMS").read_text().splitlines():
        digest, name = line.split()
        check(name not in sums, f"Entrada duplicada: {name}")
        sums[name] = digest
    check(sums.keys() == CASES, "Manifiesto sin los siete OMV definitivos")
    for name, digest in sums.items():
        check(sha256(args.entradas / name) == digest, f"SHA-256 incorrecto: {name}")

    deployment = Path(subprocess.check_output(
        ["flatpak", "info", "--show-location", APP], text=True).strip())
    pb = schema(deployment)
    identity = {"head": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT,
                                                text=True).strip(),
                "script": sha256(Path(__file__)), "jmo": LINUX_JMO,
                "gui": {name: sha256(ROOT / "tests/gui/e2e" / name) for name in
                        ("bivariate.py", "cdp.py", "desktop.py", "launch.sh", "run_bivariate.py")},
                "flatpak": deployment.name, "inputs": sums}
    args.salida.mkdir(parents=True, exist_ok=True)
    remaining = sorted(CASES - {PILOT})
    cases = args.caso or (remaining if args.restantes else [PILOT])
    if args.lote:
        cases.extend(remaining)
    with (args.salida / ".lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        with tempfile.TemporaryDirectory(prefix="sara-9d-", dir=args.perfil) as work:
            with ZipFile(args.jmo) as archive:
                archive.extractall(work)
            return run_cases(cases, args.salida, identity, lambda name, attempt:
                             validate(args.entradas / name, Path(work) / "saRa",
                                      args.perfil, attempt, pb))


if __name__ == "__main__":
    sys.exit(main())
