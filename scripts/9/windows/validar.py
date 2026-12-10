"""Windows desktop adapter and the two approved 9D Windows checks."""

from contextlib import contextmanager
import math
from pathlib import Path
import re
import subprocess
import tempfile

from cdp import CDP
from desktop import Jamovi, until
from intercambio_omv import (cells, check, check_superiority, close_real, compare,
                             messages, recalculate, snapshot, write_probe_input)
from run import write_json

REPAIR = {
    "Integral_CA_Windows.omv": ((39.032681, 41.517215, 40.871958, 44.952538), "96[.,]28"),
    "Filtros_Pesos_ES_Windows.omv": ((39.254019, 40.680169, 40.871958, 43.956163), "95[.,]7"),
}
LIMITS = ("cilMed[1]", "ciuMed[1]", "cilMed[2]", "ciuMed[2]")
DLL = re.compile(r"DLL\s+['\"]?lmom\b", re.IGNORECASE)
LOAD_ERROR = re.compile(r"\bDLL\b|unable to load shared object|LoadLibrary", re.IGNORECASE)


def verify_messages(analyses):
    for analysis in analyses:
        for location, message in messages(analysis).items():
            check(location[-1] not in ("error", "analysis", "stacktrace")
                  and not (location[-1] == "notice" and message[0] == 0)
                  and not LOAD_ERROR.search(str(message)),
                  f"Error o DLL en {analysis.name}: {message}")


def repair_comparison(name):
    values, confidence = REPAIR[name]
    expected = dict(zip(LIMITS, values))

    def cell(delta):
        location = delta["ubicacion"]
        first, second = delta["original"], delta["recalculado"]
        return (location[2] == "wilcoxT" and location[-3] == "cisMedps"
                and location[-2] in expected and location[-1] == 0
                and first == ("number", "d", "nan") and second is not None
                and second[:2] == ("number", "d") and isinstance(second[2], float)
                and close_real(second[2], expected[location[-2]]))

    def note(delta):
        location = delta["ubicacion"]
        first, second = delta["original"], delta["recalculado"]
        return (location[2] == "wilcoxT" and location[-4] == "cisMedps"
                and location[-3] == "footnote" and location[-2] in ("cilMed[1]", "cilMed[2]")
                and location[-1] == 0 and bool(first) and bool(second)
                and all(DLL.search(text) for text in first)
                and any(re.search(rf"95\s*%.*{confidence}\s*%", text) for text in second)
                and not any(LOAD_ERROR.search(text) for text in second))

    def verify(data, before, saved, after, out):
        compare(data, before, saved, after, out, cell_equivalence=cell, message_equivalence=note)
        analysis, = [a for a in after if a.ns == "saRa" and a.name == "wilcoxT"]
        actual = {location[-2]: value for location, kind, encoding, value in cells(analysis.results)
                  if location[-3] == "cisMedps" and location[-2] in expected and location[-1] == 0
                  and (kind, encoding) == ("number", "d")}
        notes = {location[-2]: value for location, value in messages(analysis).items()
                 if location[-4:-2] == ("cisMedps", "footnote") and location[-1] == 0
                 and location[-2] in ("cilMed[1]", "cilMed[2]")}
        write_json(out / "wilcoxon.json", {"esperados_linux": expected, "obtenidos": actual,
                                          "notas": notes})
        check(actual.keys() == expected.keys() and all(
            isinstance(actual[key], float) and math.isfinite(actual[key])
            and close_real(actual[key], value) for key, value in expected.items()),
            "Los cuatro límites Wilcoxon no coinciden con la referencia Linux")
        check(notes.keys() == {"cilMed[1]", "cilMed[2]"} and all(
            any(re.search(rf"95\s*%.*{confidence}\s*%", text) for text in texts)
            for texts in notes.values()), "Faltan las notas de confianza de Wilcoxon")
        verify_messages(after)

    return verify


def desktop_windows(binary):
    @contextmanager
    def launch(module, locale, write_fixture, filename, *, profile_parent, logs):
        # The ZIP's module directory already contains the audited candidate. Windows'
        # native known folders belong to the separate account used for validation.
        with tempfile.TemporaryDirectory(prefix="sara-gui-", dir=profile_parent) as work:
            folder = Path(work)
            fixture = folder / filename
            write_fixture(fixture)
            chromium = folder / "chromium"
            chromium.mkdir()
            process = subprocess.Popen([str(binary), str(fixture), f"--user-data-dir={chromium}",
                                        "--remote-debugging-address=127.0.0.1",
                                        "--remote-debugging-port=0", "--disable-gpu"],
                                       cwd=binary.parent, stdout=subprocess.DEVNULL,
                                       stderr=subprocess.DEVNULL)
            client = None
            try:
                def port():
                    check(process.poll() is None, f"jamovi terminó ({process.returncode})")
                    active = chromium / "DevToolsActivePort"
                    if active.is_file():
                        lines = active.read_text(encoding="ascii").splitlines()
                        if lines and lines[0].isdigit():
                            return int(lines[0])
                    return None

                client = CDP(until(port, "jamovi no abrió CDP", timeout=60))
                gui = Jamovi(client)
                gui.fixture_path = fixture
                yield gui
            finally:
                if client:
                    client.socket.close()
                if process.poll() is None:
                    subprocess.run(["taskkill.exe", "/PID", str(process.pid), "/T", "/F"],
                                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=20)
                    process.wait(timeout=20)
                write_json(logs.with_suffix(".json"), {"codigo_salida": process.returncode})
    return launch


def validate(source, module, work, out, pb, launch, repair):
    data, original = snapshot(source, pb)

    def verify(before_data, before, after_data, after, attempt):
        if repair:
            repair_comparison(source.name)(before_data, before, after_data, after, attempt)
        else:
            compare(before_data, before, after_data, after, attempt)
            verify_messages(after)

    recalculate(source, module, work, out, pb, data, original,
                launch=launch, compare_output=verify, suffix="_Recalculado_Windows")


def superiority(source, module, work, out, pb, launch):
    data, _ = snapshot(source, pb)
    locale = data["metadata"]["document"]["resultsLanguage"]
    with launch(module, locale, lambda path: write_probe_input(source, path),
                source.name, profile_parent=work, logs=out / "superioridad") as gui:
        check_superiority(gui, data, (), out, pb)
    _, analyses = snapshot(out / "superioridad.omv", pb)
    verify_messages(analyses)
