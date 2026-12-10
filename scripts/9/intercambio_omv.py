"""Reopen Windows OMVs and recalculate in the isolated Linux jamovi desktop."""

import argparse
import base64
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


def schema(deployment):
    path, = deployment.glob("files/lib/python*/site-packages/jamovi/server/jamovi_pb2.py")
    spec = importlib.util.spec_from_file_location("jamovi_pb2", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def cells(result, path=()):
    path = (*path, result.name)
    if result.HasField("table"):
        for column in result.table.columns:
            for index, cell in enumerate(column.cells):
                kind = cell.WhichOneof("cellType")
                if kind in ("d", "i"):
                    value = getattr(cell, kind)
                    yield (*path, column.name, index), (
                        str(value) if kind == "d" and not math.isfinite(value) else value)
    for kind in ("group", "array"):
        if result.HasField(kind):
            for index, child in enumerate(getattr(result, kind).elements):
                yield from cells(child, (*path, index))


def errors(result):
    if result.HasField("error"):
        yield result.error.message
    if result.HasField("notice") and result.notice.type == 0:
        yield result.notice.content
    for kind in ("group", "array"):
        if result.HasField(kind):
            for child in getattr(result, kind).elements:
                yield from errors(child)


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


def check_superiority(gui, data, analyses, attempt, pb):
    expected = superiority_reference(data)
    gui.open("umw")
    context, _ = gui.options()
    until(lambda: gui.js("!!document.querySelector('.silky-variable-supplier')", context),
          "Selector de variables de Mann–Whitney")
    transfer(gui, "X", 0)
    transfer(gui, "Y", 0)
    transfer(gui, "Grupo", 1)
    locale = data["metadata"]["document"]["resultsLanguage"]
    label = SUPERIORITY_LABEL[locale]
    set_control(gui, "label", label, '.querySelector("input").checked', True)
    gui.settle(lambda state: any(
        {"X", "Y", label}.issubset({value for row in table["rows"] for value in row})
        for table in state["tables"]))
    probe = attempt / "superioridad.omv"
    _, saved = save(gui, probe, lambda path: snapshot(path, pb))
    existing = {a.analysisId for a in analyses}
    analysis, = [a for a in saved if a.name == "umw" and a.analysisId not in existing]
    table, = [element.table for element in analysis.results.group.elements
              if element.name == "mwutest"]
    columns = {column.name: column.cells for column in table.columns}
    observed = {name.s: value.d for name, value in
                zip(columns["var[pSup]"], columns["stat[pSup]"])
                if value.WhichOneof("cellType") == "d"}
    write_json(attempt / "superioridad.json", {"esperado": expected, "obtenido": observed})
    check(observed == expected, "Probabilidad de superioridad distinta para X o Y")


def validate(source, module, profile, attempt, pb):
    original_data, original = snapshot(source, pb)
    locale = original_data["metadata"]["document"]["resultsLanguage"]
    targets = {a.analysisId for a in original if a.ns == "saRa"}
    check(targets, "El OMV no contiene análisis saRa")
    returned = attempt / source.name.replace("_Windows", "_Retorno_Linux")
    with desktop(module, locale, lambda path: shutil.copyfile(source, path),
                 source.name, profile_parent=profile, logs=attempt / "desktop") as gui:
        until(gui.results_context, "No aparecen resultados del OMV")
        wait_recalculation(gui, pb, targets)
        output_data, output = save(gui, returned, lambda path: snapshot(path, pb))
    compare(original_data, original, output_data, output, attempt)
    with desktop(module, locale, lambda path: shutil.copyfile(returned, path),
                 source.name, profile_parent=profile, logs=attempt / "superioridad") as gui:
        until(gui.results_context, "No aparecen resultados del OMV de retorno")
        check_superiority(gui, output_data, output, attempt, pb)
    return returned


def compare(original_data, original, output_data, output, attempt):
    before = [(a.analysisId, a.ns, a.name, a.options) for a in original]
    after = [(a.analysisId, a.ns, a.name, a.options) for a in output]
    write_json(attempt / "comparacion.json", {
        "original": [{"id": a.analysisId, "name": a.name,
                      "cells": list(cells(a.results)), "errors": list(errors(a.results))}
                     for a in original],
        "recalculado": [{"id": a.analysisId, "name": a.name,
                         "cells": list(cells(a.results)), "errors": list(errors(a.results))}
                        for a in output],
        "integridad": {key: original_data[key] == output_data[key] for key in original_data},
        "analisis_y_opciones": before == after,
    })
    for key in original_data:
        check(original_data[key] == output_data[key], f"Integridad OMV: {key}")
    check(before == after, "Diferen los análisis u opciones guardados")
    for a, b in zip(original, output):
        check((list(errors(a.results)), a.error) == (list(errors(b.results)), b.error),
              f"Errores distintos en {a.name}")
        check(list(cells(a.results)) == list(cells(b.results)),
              f"Valores numéricos distintos en {a.name}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--entradas", type=Path, required=True)
    parser.add_argument("--jmo", type=Path, required=True)
    parser.add_argument("--salida", type=Path, required=True)
    parser.add_argument("--perfil", type=Path, default=Path.home() / ".local/share/saRa-validation")
    parser.add_argument("--restantes", action="store_true")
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
    pilot = args.salida / PILOT / "PASS.json"
    cases = sorted(CASES - {PILOT}) if args.restantes else [PILOT]

    def verified(path):
        record = json.loads(path.read_text())
        returned = path.parent / record["return"]
        current = {key: value for key, value in identity.items() if key != "head"}
        previous = {key: value for key, value in record["identity"].items() if key != "head"}
        check(previous == current and sha256(returned) == record["sha256"],
              f"Checkpoint inválido: {path.name}")

    if args.restantes:
        check(pilot.is_file(), "Primero debe pasar el piloto")
        verified(pilot)
    with tempfile.TemporaryDirectory(prefix="sara-9d-", dir=args.perfil) as work:
        with ZipFile(args.jmo) as archive:
            archive.extractall(work)
        for name in cases:
            folder = args.salida / name
            folder.mkdir(exist_ok=True)
            checkpoint = folder / "PASS.json"
            if checkpoint.exists():
                verified(checkpoint)
                continue
            attempt = Path(tempfile.mkdtemp(prefix="intento-", dir=folder))
            try:
                returned = validate(args.entradas / name, Path(work) / "saRa",
                                    args.perfil, attempt, pb)
                write_json(checkpoint, {"identity": identity,
                                        "return": str(returned.relative_to(folder)),
                                        "sha256": sha256(returned)})
                print(f"PASS {name}", flush=True)
            except Exception as error:
                write_json(attempt / "FAIL.json", {"identity": identity, "error": str(error)})
                raise


if __name__ == "__main__":
    main()
