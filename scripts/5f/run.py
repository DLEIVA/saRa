"""Resumable phase 5 audit, invoked from the maintainer's Linux terminal."""
import argparse
from collections import Counter
from datetime import datetime, timezone
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import zipfile

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts/5f"
BASE = "2b1d7b7bde308fbfab6b3565c09aa25b73f27fe3"
PRODUCT = "b2cc623448ab14a7256addb43ddb59c27601a5e0"
PORTABLE = "5bd42c5e9965522595f479a59e8ab86d1fdcb542"
TEST = "tests/testthat/test-categorical-plot-theme.R"
ARCHIVES = {
    "5B/evidencia-5B.3.zip": "a7c426368e73d4ee1ad81b20ffd4b45e274d08dd9742b7f2ebbc5ec61378883c",
    "5C/evidencia-5C.3.zip": "768b1503cf7a4ac3f61fd080973430ffd97666933579d01a0a81b0657f8fe193",
    "evidencia-5D.2.zip": "c737b4cd5541d9c7bba70e62071cc81ba6494417c02f8a312a832d7168389b6d",
    "evidencia-5D.3.zip": "442e4a7ec170709aae95dad4cb2bf68b2e94be1ea84646a39742f993814aa830",
    "evidencia-5E.2.zip": "d8317e31b39d6d55bd4904efd8ea9e77c562bd974a1f34e34d389f522fe0cdb1",
    "evidencia-5E.2-compatibilidad.zip": "72cc2dae58c3e8c3810922fabeaff8cc1e036a9c80f76b613575bedd10f83553",
    "evidencia-5E.3.zip": "c23f6654d6edc7fa32beb486b46f915b7a1bd822af72d85913b6ccd22839e671",
}
LIMIT = re.compile(r"\[ FAIL (\d+) \| WARN (\d+) \| SKIP (\d+) \| PASS (\d+) \]")
INCIDENT = re.compile(r"(Warning|Failure|Error) \('test-")
R_LOCAL = ["Rscript", "--vanilla"]
FLATPAK = ["flatpak", "run", "--unshare=network"]
APP = "org.jamovi.jamovi"


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def checksum(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest() if hasattr(hashlib, "file_digest") else hash_stream(stream)


def hash_stream(stream):
    digest = hashlib.sha256()
    for block in iter(lambda: stream.read(1024 * 1024), b""):
        digest.update(block)
    return digest.hexdigest()


def manifest(folder):
    return {str(p.relative_to(folder)): checksum(p)
            for p in sorted(folder.rglob("*")) if p.is_file()}


def git(*args):
    return subprocess.check_output(["git", "-C", ROOT, *args], text=True).strip()


def atomic(path, content):
    with tempfile.NamedTemporaryFile(mode="w", encoding="utf-8", dir=path.parent, delete=False) as out:
        out.write(content)
    Path(out.name).replace(path)


def incidents(path):
    lines = path.read_text(errors="replace").splitlines()
    result = Counter()
    seen = set()
    for index, line in enumerate(lines):
        if line.startswith("• Known "):
            result.update([(line, lines[index + 1].strip())])
        if INCIDENT.match(line):
            entry = (line, lines[index + 1].strip())
            # testthat may reprint the same failure in its final summary.
            if line.startswith("Warning") or entry not in seen:
                result.update([entry])
            seen.add(entry)
    return result


def counts(path):
    matches = LIMIT.findall(path.read_text(errors="replace"))
    require(matches, f"No final testthat counts in {path}")
    return tuple(map(int, matches[-1]))


def archive_source(commit, destination):
    destination.mkdir()
    with tempfile.TemporaryFile() as tar:
        subprocess.run(["git", "-C", ROOT, "archive", commit], stdout=tar, check=True)
        tar.seek(0)
        subprocess.run(["tar", "-xf", "-", "-C", destination], stdin=tar, check=True)
    return destination


class Audit:
    def __init__(self, evidence, output, work, candidate):
        self.evidence = evidence
        self.output = output
        self.work = work
        self.candidate = candidate
        self.tmp = work / "tmp"
        self.tmp.mkdir()
        self.status = {}
        self.current = None

    def summary(self):
        lines = ["# Auditoría local 5F", "", f"- Referencia: `{BASE}`",
                 f"- Candidato funcional: `{PRODUCT}`",
                 f"- Infraestructura y pruebas: `{self.candidate}`", "",
                 "| Fase | Unidad | Resultado |", "| --- | --- | --- |"]
        for phase, unit, action in self.units():
            lines.append(f"| {phase} | {unit} | {self.status.get(unit, 'Pendiente')} |")
        for unit in ("suites-local-base", "suites-local-candidate",
                     "suites-native-base", "suites-native-candidate", "catalogues"):
            marker = self.output / f"{unit}.json"
            if unit in self.status and self.status[unit] in ("Verificado", "Reutilizado") and marker.is_file():
                attempt = self.output / json.loads(marker.read_text())["attempt"]
                key = attempt / "result.txt"
                if key.is_file():
                    lines.extend(["", f"**{unit}**", "", "```text", key.read_text().strip(), "```"])
        lines.extend(["", "La GUI se acredita con evidencias archivadas. "
                      "La aceptación manual y la revisión independiente siguen pendientes.", ""])
        atomic(self.output / "RESUMEN.md", "\n".join(lines))

    def event(self, message):
        print(message, flush=True)
        with (self.output / "progreso.log").open("a", encoding="utf-8") as log:
            print(datetime.now(timezone.utc).isoformat(timespec="seconds"), message, file=log)

    def cmd(self, args, log, *, cwd=None, expected=0, extra_env=None):
        env = dict(os.environ, TMPDIR=str(self.tmp), NO_COLOR="1")
        env.update(extra_env or {})
        with log.open("wb") as stream:
            print("+", subprocess.list2cmdline([str(a) for a in args]), file=self.progress, flush=True)
            result = subprocess.run(args, cwd=cwd or ROOT, env=env, stdout=stream, stderr=subprocess.STDOUT)
        require(result.returncode == expected,
                f"{log.name}: salida {result.returncode}, esperada {expected}")
        return log

    def native(self):
        return [*FLATPAK, f"--filesystem={self.work}", f"--env=TMPDIR={self.tmp}",
                f"--env=SARA_5F_CONTINGENCY_FIXTURE={self.fixtures()}",
                "--command=Rscript", APP, "--vanilla"]

    def extract(self, name):
        destination = self.work / name.removesuffix(".zip")
        if not destination.exists():
            source = self.evidence / name
            require(checksum(source) == ARCHIVES[name], f"SHA-256 incorrecto: {source}")
            with zipfile.ZipFile(source) as archive:
                archive.extractall(destination)
        return destination

    def fixtures(self):
        path = self.work / "fixture-5a.R"
        if not path.exists():
            path.write_text(subprocess.check_output(
                ["git", "-C", ROOT, "show", f"{PRODUCT}:tests/testthat/test-5a-contingency-tables.R"],
                text=True))
        return path

    def evidence_check(self, out):
        base = self.evidence / "GUI-2"
        require(checksum(base / "manifest.json") ==
                "c300271134eee67f9914e8402fc40dd32053feecf1caf19935622bb788128759",
                "Cambió la identidad del manifiesto GUI-2")
        rows = json.loads((base / "manifest.json").read_text())["files"]
        require(rows, "Manifiesto GUI-2 vacío")
        for row in rows:
            path = base / row["file"]
            require(path.is_relative_to(base) and path.stat().st_size == row["bytes"]
                    and checksum(path) == row["sha256"], f"GUI-2: {path}")
        lines = [f"GUI-2: {len(rows)} archivos; manifest.json {checksum(base / 'manifest.json')}"]
        for name, digest in ARCHIVES.items():
            source = self.evidence / name
            require(checksum(source) == digest, f"SHA-256 incorrecto: {source}")
            lines.append(f"{digest}  {name}")
        for key in ("5D.2", "5E.2", "5E.2-compatibilidad"):
            folder = self.extract(f"evidencia-{key}.zip")
            self.cmd(["sha256sum", "--check", "--strict", "SHA256SUMS"],
                     out / f"manifiesto-{key}.log", cwd=folder)
        (out / "evidencias.txt").write_text("\n".join(lines) + "\n")

    def runtime(self, out):
        code = ('cat(R.version.string, "\\n"); '
                'cat("jmvcore", as.character(packageVersion("jmvcore")), "\\n")')
        self.cmd([*R_LOCAL, "-e", code + '''
            stopifnot(getRversion() == "4.6.2", packageVersion("jmvcore") == "28.3")
            for (p in c("testthat", "devtools", "jmvtools", "ggplot2", "ggrepel"))
                cat(p, as.character(packageVersion(p)), "\\n")
        '''], out / "local.log")
        bootstrap = self.extract("evidencia-5E.2-compatibilidad.zip") / "native-bootstrap.R"
        native_code = bootstrap.read_text() + '''
            stopifnot(getRversion() == "4.5.0", packageVersion("jmvcore") == "2.7.12")
            for (p in c("testthat", "pkgload", "ggplot2", "ggrepel"))
                cat(p, as.character(packageVersion(p)), "\n")
        '''
        self.cmd([*self.native(), "-e", native_code], out / "native.log")
        self.cmd(["flatpak", "info", APP], out / "flatpak.log")
        self.cmd([*FLATPAK, "--command=jamovi", APP, "--version"], out / "jamovi.log")

    def verify_resume_runtime(self):
        marker = self.output / "entorno.json"
        if not marker.exists():
            return
        previous = self.output / json.loads(marker.read_text())["attempt"]
        require(previous.parent == self.output and previous.is_dir(),
                "Checkpoint de entorno inválido")
        current = self.work / "resume-runtime"
        current.mkdir()
        with (current / "comandos.log").open("w") as self.progress:
            self.runtime(current)
        for file in ("local.log", "native.log", "jamovi.log"):
            require(checksum(current / file) == checksum(previous / file),
                    f"Cambió el entorno ({file}); conservar la corrida y elegir otra salida")

    def contracts(self, out):
        paths = ["DESCRIPTION", "NAMESPACE", "jamovi", ":(glob)R/*.h.R"]
        self.cmd(["git", "diff", "--exit-code", BASE, PRODUCT, "--", *paths],
                 out / "contratos.log")
        require(git("diff", "--name-only", PORTABLE, self.candidate, "--", "tests/testthat") == TEST,
                "Debe atribuirse el cambio acumulado de PASS al fichero estático")
        self.cmd(["git", "diff", "--exit-code", PRODUCT, self.candidate, "--",
                  *paths, "R", "data", "inst"], out / "candidato-funcional.log")
        (out / "refs.txt").write_text("\n".join(
            f"{ref} {git('rev-parse', ref + '^{tree}')}"
            for ref in (BASE, PRODUCT, PORTABLE, self.candidate)) + "\n")
        (out / "git-status.txt").write_text(git("status", "--short", "--branch", "--ignored") + "\n")

    def equivalence(self, out, platform, group, *, reference=BASE, product=PRODUCT):
        d = self.extract("evidencia-5D.2.zip")
        e = self.extract("evidencia-5E.2.zip")
        categories = self.extract("evidencia-5E.2-compatibilidad.zip")
        runner = R_LOCAL if platform == "local" else self.native()
        harnesses = {
            "abc": [(SCRIPTS / "capture.R", self.fixtures())],
            "d": [(d / f"{name}.R", d) for name in ("capture", "transitions", "oracle")],
            "e": [(e / f"{name}.R", e) for name in ("capture", "lifecycle", "extended")],
        }[group]
        # Use the same portable test fixture and archived translation inputs on both sides.
        e_inputs = self.work / "categorical-inputs"
        e_inputs.mkdir(exist_ok=True)
        for file in ("es.json", "ca.json"):
            shutil.copyfile(e / file, e_inputs / file)
        shutil.copyfile(categories / "test-5e1-categorical-plots.R", e_inputs / "test-5e1-categorical-plots.R")
        bootstrap = (d / "native-bootstrap.R").read_text() + "\n" if platform == "native" else ""
        trees = {side: archive_source(ref, self.work / f"{self.current.name}-{side}")
                 for side, ref in (("base", reference), ("candidate", product))}
        for original, inputs in harnesses:
            text = original.read_text()
            # Source the common 5A fixture externally, leaving both exports untouched.
            text = text.replace('"tests/testthat/test-5a-contingency-tables.R"',
                                'Sys.getenv("SARA_5F_CONTINGENCY_FIXTURE")')
            if group == "e":
                inputs = e_inputs
                if platform == "native" and (e / f"native-{original.name}").exists():
                    text = (e / f"native-{original.name}").read_text()
                    text = text.replace('"tests/testthat/test-5a-contingency-tables.R"',
                                        'Sys.getenv("SARA_5F_CONTINGENCY_FIXTURE")')
                    prefix = ""
                else:
                    prefix = bootstrap
            else:
                prefix = bootstrap
            harness = out / original.name
            harness.write_text(prefix + text)
            runnable = self.work / f"{self.current.name}-{original.name}"
            shutil.copyfile(harness, runnable)
            result = {}
            for side, tree in trees.items():
                target = self.work / f"{self.current.name}-{original.stem}-{side}.rds"
                self.cmd([*runner, runnable, tree, target, inputs],
                         out / f"{original.stem}-{side}.log",
                         extra_env={"SARA_5F_CONTINGENCY_FIXTURE": str(self.fixtures())})
                require(target.is_file(), f"Falta captura: {target.name}")
                result[side] = target
                shutil.copyfile(target, out / f"{original.stem}-{side}.rds")
            self.cmd([*R_LOCAL, SCRIPTS / "compare.R", result["base"], result["candidate"]],
                     out / f"{original.stem}-compare.log")

    def suites(self, out, platform, side):
        previous = self.extract("evidencia-5E.2-compatibilidad.zip")
        frozen = self.work / f"{self.current.name}-native-suite.R"
        shutil.copyfile(previous / "native-suite.R", frozen)
        local = platform == "local"
        expected = 0 if local else 1
        historical = (0, 0, 3) if local else (4, 3, 0)
        focus = "^categorical-plot-theme$"

        def run(ref, label, filter_value=None):
            tree = archive_source(ref, self.work / f"{self.current.name}-{label}")
            if local:
                expression = "devtools::load_all(); devtools::test()"
                if filter_value:
                    expression = ("devtools::load_all(); "
                                  f'devtools::test(filter="{filter_value}", reporter="progress")')
                command = [*R_LOCAL, "-e", expression]
            else:
                command = [*self.native(), frozen, tree]
                if filter_value:
                    command.append(filter_value)
            return self.cmd(command, out / f"{label}.log", cwd=tree,
                            expected=0 if filter_value else expected)

        known = incidents(previous / f"{platform}-base.log")
        require(known, "Sin firmas históricas")
        report = []
        if side == "base":
            ref, label = BASE, "referencia"
            passes = 3403 if local else 3401
        else:
            old = counts(run(PORTABLE, "estatica-anterior", focus))
            new = counts(run(self.candidate, "estatica-ampliada", focus))
            require(old[:3] == new[:3] == (0, 0, 0), "Incidencias en la prueba estática focalizada")
            delta = new[3] - old[3]
            report.append(f"PASS estáticos: {old[3]} → {new[3]} (delta {delta:+d})")
            ref, label = self.candidate, "candidato"
            passes = (3621 if local else 3619) + delta
        path = run(ref, label)
        observed = counts(path)
        require(observed == (*historical, passes),
                f"{label}: recuentos {observed}, esperados {(*historical, passes)}")
        require(incidents(path) == known, f"{label}: cambiaron las incidencias históricas")
        report.append(f"{label}: FAIL {observed[0]} | WARN {observed[1]} | "
                      f"SKIP {observed[2]} | PASS {observed[3]}")
        (out / "result.txt").write_text("\n".join(report) + "\n")

    def node(self):
        return subprocess.check_output(
            [*R_LOCAL, "-e", 'cat(get("node", environment(jmvtools::prepare))())'],
            text=True, cwd=ROOT).strip()

    def tools(self, out):
        commands = {
            "selectores": [self.node(), ROOT / "tests/gui/frequency-selectors.cjs"],
            "python": [sys.executable, "-B", "-m", "unittest", "discover",
                       "-s", "tests/gui/e2e", "-p", "test_*.py"],
            "bash": ["bash", "-n", "tests/gui/e2e/launch.sh"],
        }
        for label, command in commands.items():
            self.cmd(command, out / f"{label}.log")

    def catalogues(self, out):
        archive = self.extract("evidencia-5D.2.zip")
        script = self.work / "catalogues.mjs"
        text = (archive / "catalogues.mjs").read_text()
        text = re.sub(r"const parserPath=.*?;", "const parserPath=process.env.SARA_5F_GETTEXT;", text, count=1)
        script.write_text(text)
        parser = subprocess.check_output([*R_LOCAL, "-e",
            'cat(system.file("node_modules/jamovi-compiler/node_modules/gettext-parser/index.js", package="jmvtools"))'],
            text=True).strip()
        require(Path(parser).is_file(), "gettext-parser de jmvtools no localizado")
        results = []
        for side, ref in (("base", BASE), ("candidate", PRODUCT)):
            tree = archive_source(ref, self.work / f"prepare-{side}")
            before = manifest(tree / "R")
            tracked = self.work / f"tracked-{side}"
            tracked.mkdir()
            shutil.copytree(tree / "jamovi/i18n", tracked / "jamovi/i18n")
            self.cmd([*R_LOCAL, "-e", "stopifnot(jmvtools::prepare()==0L); "
                      "stopifnot(jmvtools::i18nUpdate()==0L)"], out / f"{side}-prepare.log", cwd=tree)
            require(manifest(tree / "R") == before, f"{side}: R regenerado difiere del versionado")
            results.append(manifest(tree / "build"))
            require(results[-1], f"{side}: preparación no produjo build")
            self.cmd([self.node(), script, tree / "jamovi/i18n"], out / f"{side}-catalogues.log",
                     cwd=tracked, extra_env={"SARA_5F_GETTEXT": parser})
            shutil.copytree(tree / "jamovi/i18n", out / f"{side}-i18n")
        require(results[0] == results[1], "Preparación nativa: los árboles build difieren")
        (out / "result.txt").write_text(
            "R regenerado idéntico a cada árbol versionado; build de preparación idéntico.\n"
            "Catálogos ES/CA extraídos equivalentes a los PO versionados.\n"
            "Salidas EN/ES/CA: véanse las capturas R de distribuciones y gráficos categóricos, y la matriz GUI archivada.\n")
        (out / "build-manifest.json").write_text(json.dumps(results[0], indent=2) + "\n")

    def units(self):
        yield "5F.1", "contratos", self.contracts
        yield "5F.1", "evidencias", self.evidence_check
        yield "5F.1", "entorno", self.runtime
        for platform in ("local", "native"):
            for group in ("abc", "d", "e"):
                yield "5F.2", f"equivalencia-{group}-{platform}", (
                    lambda out, p=platform, g=group: self.equivalence(out, p, g))
        for platform in ("local", "native"):
            for side in ("base", "candidate"):
                yield "5F.3", f"suites-{platform}-{side}", (
                    lambda out, p=platform, s=side: self.suites(out, p, s))
        yield "5F.3", "herramientas", self.tools
        yield "5F.4", "catalogues", self.catalogues

    def execute(self, through):
        for phase, unit, action in self.units():
            if phase > through:
                break
            marker = self.output / f"{unit}.json"
            if marker.exists():
                record = json.loads(marker.read_text())
                attempt = self.output / record["attempt"]
                require(attempt.parent == self.output and attempt.is_dir()
                        and manifest(attempt) == record["files"],
                        f"Checkpoint alterado: {unit}; conservarlo y usar otra carpeta de ejecución")
                self.status[unit] = "Reutilizado"
                self.event(f"{phase} {unit}: reutilizado")
                self.summary()
                continue
            attempt = Path(tempfile.mkdtemp(prefix=f"{unit}-", dir=self.output))
            self.current = attempt
            self.status[unit] = "En curso"
            self.summary()
            self.event(f"{phase} {unit}: {attempt.name}")
            try:
                with (attempt / "comandos.log").open("w") as self.progress:
                    action(attempt)
                atomic(marker, json.dumps({"attempt": attempt.name, "files": manifest(attempt)}, indent=2) + "\n")
                self.status[unit] = "Verificado"
            except BaseException as error:
                self.status[unit] = "Interrumpido" if isinstance(error, KeyboardInterrupt) else "Error"
                (attempt / "error.txt").write_text(f"{type(error).__name__}: {error}\n")
                raise
            finally:
                self.event(f"{phase} {unit}: {self.status[unit]}")
                self.summary()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evidencias", required=True, type=Path, help="Carpeta saRa_GUI_Validation sincronizada")
    parser.add_argument("--salida", required=True, type=Path, help="Carpeta de checkpoints y logs en Dropbox")
    parser.add_argument("--hasta", choices=("5F.1", "5F.2", "5F.3", "5F.4"), default="5F.4")
    args = parser.parse_args()
    evidence, output = args.evidencias.resolve(), args.salida.resolve()
    require(evidence.is_dir(), f"No existe la carpeta de evidencias: {evidence}")
    require(not output.is_relative_to(ROOT) and not evidence.is_relative_to(output)
            and output != evidence, "La salida debe estar fuera del repo y de las evidencias de entrada")
    require(not git("status", "--porcelain", "--untracked-files=all"),
            "Se necesita un árbol Git limpio para fijar el árbol de pruebas")
    candidate = git("rev-parse", "HEAD")
    output.mkdir(parents=True, exist_ok=True)
    with (output / ".lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError as error:
            raise RuntimeError(f"Ya hay una ejecución activa en {output}") from error
        identity = {"reference": BASE, "functional": PRODUCT, "portable": PORTABLE,
                    "head": candidate, "evidence": str(evidence)}
        record = output / "identidad.json"
        if record.exists():
            require(json.loads(record.read_text()) == identity,
                    "La carpeta pertenece a otros insumos; conserve los resultados y elija otra salida")
        else:
            atomic(record, json.dumps(identity, indent=2) + "\n")
        with tempfile.TemporaryDirectory(prefix="sara-5f-") as work:
            audit = Audit(evidence, output, Path(work), candidate)
            audit.verify_resume_runtime()
            audit.execute(args.hasta)
        print(f"Resumen: {output / 'RESUMEN.md'}", flush=True)


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: signal.raise_signal(signal.SIGINT))
    try:
        main()
    except KeyboardInterrupt:
        print("Interrumpido. Reejecute el mismo comando para reanudar.", file=sys.stderr)
        sys.exit(130)
    except (OSError, ValueError, RuntimeError, subprocess.SubprocessError) as error:
        print(f"5F detenido: {error}", file=sys.stderr)
        sys.exit(1)
