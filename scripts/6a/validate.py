"""Build and validate the reviewed 6A checkpoint from the maintainer's Linux terminal."""

import argparse
import fcntl
from html import escape
import json
from pathlib import Path
import re
import runpy
import shutil
import signal
import subprocess
import sys
import tempfile
from zipfile import ZipFile

import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "tests/gui/e2e"))
from gui import CONTROL_CASES, run_case
from run_bivariate import catalog, module_identity

PHASE5 = runpy.run_path(str(ROOT / "scripts/5f/run.py"))
Audit = PHASE5["Audit"]
archive_source = PHASE5["archive_source"]
atomic = PHASE5["atomic"]
checksum = PHASE5["checksum"]
git = PHASE5["git"]
manifest = PHASE5["manifest"]
require = PHASE5["require"]

BASE = "769dbf33d670a5f90efe30dbeb978cbaed939b13"
PRODUCT = "8bc8c6b01a26f49a4b28986cd6b69b1a68724da0"
APP = "org.jamovi.jamovi"
LOCALES = ("en", "es", "ca")
LITERAL_SCHEMA_FIELDS = {"title", "label", "description", "content"}
CASES = ("bivcat", "bivord", "wilcoxT", *CONTROL_CASES, "omv")
ARCHIVES = {name: PHASE5["ARCHIVES"][name] for name in ("evidencia-5D.3.zip", "evidencia-5E.3.zip")}
OPTION_IDS = {
    "bivnum": ("spearmanR", "spearmanR2"),
    "umw": ("fstat",),
    "numsummary": ("h1", "h3", "box", "geomsd"),
    "ordsummary": ("h1", "h3", "box"),
    "bivmix": ("h1", "h3", "box", "geomsd"),
    "wilcoxt": ("pairs", "ciMediansps"),
    "bivord": ("gammaGK", "dSommerR", "dSommerC", "dSommerS", "barplot", "alluvial"),
    "bivcat": ("lambdaGKab", "lambdaGKba", "lambdaGKsym", "tauGKab", "tauGKba",
               "theilab", "theilba", "theilsym", "barplot", "mosaicplot"),
    "discvars": ("distros",),
}


def json_record(path, value):
    atomic(path, json.dumps(value, ensure_ascii=False, indent=2) + "\n")


def schema_contract(old, new, path=()):
    if isinstance(old, dict):
        require(isinstance(new, dict) and old.keys() == new.keys(), f"Schema keys: {path}")
        for key in old:
            if key in LITERAL_SCHEMA_FIELDS and old[key] != new[key]:
                if key == "content":
                    require(all(isinstance(value, str) and "$" not in value and not value.startswith("(")
                                for value in (old[key], new[key])), f"Computed cell changed: {path}")
                if key in ("title", "label"):
                    require(all(isinstance(value, str) and "$" not in value and not value.startswith("(")
                                for value in (old[key], new[key])), f"Dynamic label changed: {path}")
                continue
            schema_contract(old[key], new[key], (*path, key))
    elif isinstance(old, list):
        require(isinstance(new, list) and len(old) == len(new), f"Schema length: {path}")
        for index, (left, right) in enumerate(zip(old, new)):
            schema_contract(left, right, (*path, index))
    else:
        require(type(old) is type(new) and old == new, f"Schema value changed: {path}")


def po_entries(path):
    return parse_po(path.read_text(encoding="utf-8"), path.name)


def parse_po(text, name):
    pattern = r'^msgid (".*"(?:\n".*")*)\nmsgstr (".*"(?:\n".*")*)'
    keys = [tuple("".join(json.loads(line) for line in value.splitlines()) for value in match)
            for match in re.findall(pattern, text, re.M)]
    require(len(keys) == len(re.findall(r"^msgid\b", text, re.M)), f"Unsupported PO entry: {name}")
    require(len(keys) == len(dict(keys)), f"Duplicate PO key: {name}")
    return {key: value for key, value in keys if key}


def approved_terms():
    return json.loads((SCRIPTS / "terminology.json").read_text(encoding="utf-8"))


def check_terminology(locale, messages):
    for source, wording in approved_terms().items():
        require(messages.get(source) == wording[locale],
                f"{locale}: {source} must read {wording[locale]!r}")


def compiled_options(path):
    source = path.read_text(encoding="utf-8")
    match = re.search(r"\bconst options\s*=\s*", source)
    require(match is not None, f"Compiled options missing in {path.name}")
    options, _ = json.JSONDecoder().raw_decode(source[match.end():])
    return {option["name"]: option for option in options}


def dossier(output, units, status, lot="6A"):
    sections = []
    for _, key, _ in units:
        marker = output / f"{key}.json"
        if marker.is_file():
            attempt = output / json.loads(marker.read_text())["attempt"]
        else:
            attempts = sorted(output.glob(f"{key}-*"), key=lambda path: path.stat().st_mtime_ns)
            attempt = attempts[-1] if attempts else None
        if not attempt:
            continue
        figures = []
        for image in sorted(attempt.rglob("*.png")):
            relative = escape(image.relative_to(output).as_posix(), quote=True)
            figures.append(f'<figure><a href="{relative}"><img src="{relative}" loading="lazy" '
                           f'alt="{escape(image.stem)}"></a><figcaption>{escape(image.stem)}</figcaption></figure>')
        links = []
        for name in ("ayudas-y-etiquetas.json", "diagnostico-timeout.json", "arranque-timeout.json", "error.txt"):
            if (attempt / name).is_file():
                relative = escape((attempt / name).relative_to(output).as_posix(), quote=True)
                links.append(f'<a href="{relative}">{name}</a>')
        sections.append(f"<section><h2>{key} · {status.get(key, 'Pendiente')}</h2>"
                        f"<p>{' · '.join(links)}</p>"
                        f'<div class="grid">{"".join(figures)}</div></section>')
    atomic(output / "Dossier.html",
           f'<!doctype html><html lang="es"><meta charset="utf-8"><title>Validación {lot}</title>'
           '<style>body{font:16px system-ui;margin:2rem auto;max-width:1180px;padding:0 1rem}'
           '.grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(280px,1fr));gap:1rem}'
           'img{width:100%;height:auto}figure{margin:0}section{border-top:1px solid #bbb}</style>'
           f'<h1>Validación {lot} · EN/ES/CA</h1><p>Abre las capturas a tamaño completo para revisar '
           'las etiquetas y su legibilidad. El informe de ayuda compilada se conserva con los '
           'artefactos del bloque de contratos.</p>' + "".join(sections))


class Validation(Audit):
    def __init__(self, evidence, output, work, cache, head, deployment, *,
                 product=PRODUCT, reference=BASE, lot="6A"):
        super().__init__(evidence, output, work, product)
        self.product = product
        self.reference = reference
        self.lot = lot
        self.cache = cache
        self.head = head
        self.deployment = deployment

    def summary(self):
        units = list(self.units())
        rows = [f"| {key} | {self.status.get(key, 'Pendiente')} |" for _, key, _ in units]
        passed = sum(s in ("Verificado", "Reutilizado") for s in self.status.values())
        failed = sum(s == "Error" for s in self.status.values())
        atomic(self.output / "RESUMEN.md", "\n".join([
            f"# Validación local {self.lot}", "", f"- Candidato: `{self.product}`",
            f"- Automatizador: `{self.head}`", "",
            "| Comprobación | Resultado |", "| --- | --- |", *rows, "",
            f"{passed} PASS · {failed} FAIL · {len(units)-passed-failed} pendientes", "",
            "[Dossier visual](Dossier.html) · [Registro de ejecución](progreso.log)",
            "", "Revisión visual y aceptación definitiva a cargo del mantenedor.", ""]))
        dossier(self.output, units, self.status, self.lot)

    def build(self, out):
        with ZipFile(self.evidence / "evidencia-5D.3.zip") as archive:
            script = archive.read("build-candidate.sh").decode()
        require(script.count("git archive 02520b6 ") == 1
                and script.count("--build-hash 02520b6de0b5f7c490092a00f492523ba244c396") == 1,
                "Unexpected archived build procedure")
        script = script.replace("git archive 02520b6 ", f"git archive {self.product} ").replace(
            "--build-hash 02520b6de0b5f7c490092a00f492523ba244c396", f"--build-hash {self.product}")
        build_work = self.work / "native"
        build_work.mkdir()
        (out / "build.sh").write_text(script)
        self.cmd(["bash", out / "build.sh"], out / "build.log",
                 extra_env={"audit_dir": str(build_work), "dependency_cache": str(self.cache)})
        jmo = out / "saRa.jmo"
        for path in git("ls-tree", "-r", "--name-only", self.product, "--", "R").splitlines():
            reviewed = subprocess.check_output(["git", "-C", ROOT, "show", f"{self.product}:{path}"])
            require((build_work / "source" / path).read_bytes() == reviewed,
                    f"Native build changed reviewed R file: {path}")
        shutil.copyfile(build_work / "source/saRa_1.0.0.jmo", jmo)
        with ZipFile(jmo) as archive:
            archive.extractall(self.work / "module")
        identity = module_identity(self.work / "module/saRa", jmo)
        require(identity["build"] == self.product, "Unexpected build metadata")
        json_record(out / "build.json", identity)

    def module(self):
        directory = self.work / "module"
        if not directory.exists():
            record = json.loads((self.output / "build.json").read_text())
            jmo = self.output / record["attempt"] / "saRa.jmo"
            with ZipFile(jmo) as archive:
                archive.extractall(directory)
            require(module_identity(directory / "saRa", jmo)["build"] == self.product,
                    "Unexpected checkpoint build")
        return directory / "saRa"

    def contracts(self, out):
        base = archive_source(BASE, self.work / "reference")
        candidate = archive_source(PRODUCT, self.work / "candidate")
        module = self.module()
        for source in sorted((candidate / "jamovi").glob("*.yaml")):
            schema_contract(yaml.safe_load((base / source.relative_to(candidate)).read_text()),
                            yaml.safe_load(source.read_text()), (source.name,))
        translations = {}
        for locale in LOCALES[1:]:
            relative = Path("jamovi/i18n") / f"{locale}.po"
            original = po_entries(base / relative)
            expected = po_entries(candidate / relative)
            require(all(value and original.get(key, value) == value for key, value in expected.items()),
                    f"{locale}: blank or altered existing translation")
            actual = {key: values[0] for key, values in catalog(module, locale).items() if key}
            require(actual == expected, f"{locale}: compiled catalogue differs from reviewed PO")
            translations[locale] = actual
        require(translations["es"].keys() == translations["ca"].keys(), "Catalogue keys differ")

        checked_options = {}
        for name, ids in OPTION_IDS.items():
            javascript = module / "ui" / f"{name}.js"
            compiled = compiled_options(javascript)
            if name in ("numsummary", "ordsummary", "bivmix"):
                require(re.search(r'\blabel\s*:\s*"Box Plots"', javascript.read_text()) is not None,
                        f"Compiled Box Plots section missing in {name}")
                section = "Box Plots"
                checked_options[f"{name}.box-section"] = {
                    section: {"en": section, **{lang: translations[lang][section] for lang in LOCALES[1:]}}}
            approved = {option["name"]: option for option in
                        yaml.safe_load((candidate / "jamovi" / f"{name}.a.yaml").read_text())["options"]}
            for key in ids:
                option = approved[key]
                contract = {}
                for field in ("title", "description"):
                    require(compiled[key].get(field) == option.get(field),
                            f"Compiled {name}.{key}.{field} differs from reviewed YAML")
                literal = [option["title"]]
                if help_ui := option.get("description", {}).get("ui"):
                    literal.append(help_ui.strip())
                if name == "discvars":
                    choice, = (value for value in option["options"] if value["name"] == "negbinom")
                    require(choice in compiled[key]["options"], "Negative binomial choice missing")
                    literal.append(choice["title"])
                for text in literal:
                    for lang in LOCALES[1:]:
                        require(text in translations[lang], f"Missing {lang} translation: {text}")
                    contract[text] = {"en": text, **{lang: translations[lang][text] for lang in LOCALES[1:]}}
                if description := option.get("description", {}).get("R"):
                    contract["R"] = description.strip()
                checked_options[f"{name}.{key}"] = contract
        json_record(out / "ayudas-y-etiquetas.json", checked_options)

    def numeric(self, out):
        for label, ref in (("reference", BASE), ("candidate", PRODUCT)):
            source = archive_source(ref, self.work / f"numeric-{label}")
            self.cmd(["Rscript", "--vanilla", SCRIPTS / "numeric.R", source, out / f"{label}.rds"],
                     out / f"{label}.log", cwd=source)
        self.cmd(["Rscript", "--vanilla", ROOT / "scripts/5f/compare.R",
                  out / "reference.rds", out / "candidate.rds"], out / "comparison.log")

    def gui(self, analysis, locale, out):
        options = {}
        if analysis == "omv":
            prefix = f"matrix/{locale}-default-candidate"
            old_omv = self.work / f"{locale}-previous.omv"
            with ZipFile(self.evidence / "evidencia-5E.3.zip") as archive:
                old_omv.write_bytes(archive.read(f"{prefix}/saved.omv"))
                archived = json.loads(archive.read(f"{prefix}/states.json"))["saved-state"]
            schema, = (self.deployment / "files/lib").glob("python*/site-packages/jamovi/server/jamovi_pb2.py")
            sys.path.insert(0, str(schema.parent))
            try:
                from jamovi_pb2 import AnalysisResponse
            finally:
                sys.path.pop(0)
            options = {"old_omv": old_omv, "archived": archived, "schema": AnalysisResponse}
        run_case(analysis, locale, self.module(), self.work, out, **options)

    def units(self):
        yield "6A", "build", self.build
        yield "6A", "contratos", self.contracts
        yield "6A", "equivalencia-numerica", self.numeric
        for locale in LOCALES:
            for case in CASES:
                yield "6A", f"{locale}-{case}", lambda out, a=case, l=locale: self.gui(a, l, out)


def main(*, lot="6A", reference=BASE, product=PRODUCT, validation_type=Validation,
         through_choices=(), audit_archives=(), local_runtime_code=""):
    parser = argparse.ArgumentParser(description=f"Validación local de {lot} en jamovi")
    parser.add_argument("--evidencias", type=Path, default=Path.home() / "Dropbox/saRa_GUI_Validation")
    parser.add_argument("--salida", type=Path)
    parser.add_argument("--cache", type=Path, default=ROOT / "build")
    if through_choices:
        parser.add_argument("--hasta", choices=through_choices, required=True)
    args = parser.parse_args()
    evidence, cache = args.evidencias.resolve(), args.cache.resolve()
    output = (args.salida or evidence / f"{lot}-local").resolve()
    archives = {**ARCHIVES, **{name: PHASE5["ARCHIVES"][name] for name in audit_archives}}
    require(not output.is_relative_to(ROOT) and not evidence.is_relative_to(output)
            and not any(output.is_relative_to(evidence / name) for name in
                        ("GUI-2", "5B", "5C", "aceptacion-fase-5", "aceptacion-fase-5-automatizada-es",
                         *(("6A-local",) if lot == "6B" else ("6B-local",)))),
            "Use a separate evidence directory outside the checkout")
    require(not git("status", "--porcelain", "--untracked-files=all"), "A clean checkout is required")
    head = git("rev-parse", "HEAD")
    product = product or head
    require(not git("diff", "--name-only", product, head, "--", "R", "jamovi", "data",
                    "DESCRIPTION", "NAMESPACE"), "Application tree differs from the validation candidate")
    require((cache / "R4.5.0-x64-linux").is_dir(), "Cannot find the existing 5D.3 build cache")
    for name, digest in archives.items():
        require(checksum(evidence / name) == digest, f"Incorrect archive SHA-256: {name}")
    deployment = Path(subprocess.check_output(["flatpak", "info", "--show-location", APP], text=True).strip())
    installed = Path.home() / ".jamovi/modules/saRa"
    require(installed.is_dir() and not output.is_relative_to(installed), "Cannot verify installed maintenance module")
    identity = {"head": head, "functional": product, "reference": reference, "archives": archives,
                "runtime": deployment.name, "python": sys.version, "cache": manifest(cache),
                "maintenance_module": manifest(installed),
                "r": subprocess.check_output(["Rscript", "--vanilla", "-e",
                      'cat(R.version.string, as.character(packageVersion("jmvtools")), as.character(packageVersion("jmvcore")), sep="|"); '
                      + local_runtime_code],
                      text=True).strip()}
    output.mkdir(parents=True, mode=0o700, exist_ok=True)
    profile = Path.home() / ".local/share/saRa-validation"
    profile.mkdir(parents=True, mode=0o700, exist_ok=True)
    with (output / ".lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        path = output / "identidad.json"
        if path.is_file():
            require(json.loads(path.read_text()) == identity,
                    "Input identity changed. Preserve this evidence and use another output path")
        else:
            json_record(path, identity)
        try:
            with tempfile.TemporaryDirectory(prefix=f"{lot.lower()}-", dir=profile) as work:
                validation = validation_type(evidence, output, Path(work), cache, head, deployment,
                                             product=product, reference=reference, lot=lot)
                validation.execute(args.hasta if through_choices else lot)
        finally:
            require(manifest(installed) == identity["maintenance_module"],
                    "Installed maintenance module changed during validation")
    print(output / "RESUMEN.md", flush=True)


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: signal.raise_signal(signal.SIGINT))
    try:
        main()
    except KeyboardInterrupt:
        print("Interrumpido. Repite el comando para reanudar.", file=sys.stderr)
        sys.exit(130)
