"""Build and validate the native saRa module with an isolated Windows ZIP."""

import argparse
import configparser
from contextlib import contextmanager
import csv
import hashlib
import json
import os
from pathlib import Path, PurePosixPath
import re
import shutil
import stat
import struct
import subprocess
import sys
import tempfile
from zipfile import BadZipFile, ZipFile

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
sys.path.insert(0, str(HERE.parent))
from intercambio_omv import CASES, check
from validar import REPAIR, desktop_windows, superiority, validate

CACHE_SHA = "36a2db5028cedd1fdacb48a8751baa1e51bbdd047532d4a341dcef6f0b786248"
RETURNS = CASES - REPAIR.keys()
RESERVED = re.compile(r"^(?:CON|PRN|AUX|NUL|CONIN\$|CONOUT\$|(?:COM|LPT)[1-9¹²³])$",
                      re.IGNORECASE)
STAGES = ["entorno", "compilacion", "dependencias"] + [
    f"{kind}/{name}" for kind, names in (
        ("recalculo", REPAIR), ("superioridad", CASES), ("retorno", RETURNS))
    for name in sorted(names)
]


def digest(path):
    with path.open("rb") as file:
        return hashlib.file_digest(file, "sha256").hexdigest()


def json_record(path, value):
    with tempfile.NamedTemporaryFile(mode="w", encoding="utf-8", dir=path.parent,
                                     delete=False) as file:
        json.dump(value, file, ensure_ascii=False, indent=2)
        file.write("\n")
    Path(file.name).replace(path)


def safe_members(archive):
    seen = set()
    for member in archive.infolist():
        path = PurePosixPath(member.filename)
        check(path.parts and "\\" not in member.filename and not path.is_absolute()
              and all(part == part.rstrip(". ") and not re.search(r'[<>:"|?*\x00-\x1f]', part)
                      and not RESERVED.fullmatch(part.split(".")[0].rstrip())
                      for part in path.parts)
              and not stat.S_ISLNK(member.external_attr >> 16),
              f"Ruta ZIP no admitida: {member.filename}")
        key = str(path).casefold()
        check(key not in seen, f"Ruta ZIP duplicada: {member.filename}")
        seen.add(key)
        yield member, path


def extract(archive_path, destination, prefix=(), exclude=()):
    with ZipFile(archive_path) as archive:
        for member, path in safe_members(archive):
            if path.parts[:len(prefix)] != prefix:
                continue
            if exclude and path.parts[:len(exclude)] == exclude:
                continue
            relative = path.parts[len(prefix):]
            if relative:
                target = destination.joinpath(*relative)
                if member.is_dir():
                    target.mkdir(parents=True, exist_ok=True)
                else:
                    target.parent.mkdir(parents=True, exist_ok=True)
                    with archive.open(member) as source, target.open("xb") as file:
                        shutil.copyfileobj(source, file)


def inventory(library):
    rows = []
    for path in sorted(library.rglob("*")):
        if not path.is_file():
            continue
        rel = path.relative_to(library).as_posix()
        with path.open("rb") as file:
            header = file.read(64)
            if path.suffix.lower() == ".dll":
                machine = None
                if header.startswith(b"MZ") and len(header) == 64:
                    file.seek(struct.unpack_from("<I", header, 60)[0])
                    pe = file.read(6)
                    if len(pe) == 6 and pe[:4] == b"PE\0\0":
                        machine = struct.unpack_from("<H", pe, 4)[0]
                rows.append({"file": rel, "sha256": digest(path), "machine": machine,
                             "status": "PASS" if machine == 0x8664 else "FAIL"})
            elif header.startswith(b"\x7fELF") or re.search(r"\.so(?:\.|$)|\.dylib$", path.name, re.I):
                rows.append({"file": rel, "sha256": digest(path), "status": "FAIL"})
    return rows


def command(args, *, cwd=None, env=None, log=None):
    process = subprocess.run([str(x) for x in args], cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                             stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    output = process.stdout.decode("utf-8", errors="replace")
    if log is not None:
        log.write_text(output, encoding="utf-8")
    check(process.returncode == 0, f"{Path(args[0]).name} terminó con código {process.returncode}")
    return output.strip()


def r_command(binary, script, *args):
    if binary.name.lower() == "rscript.exe":
        return [binary, "--vanilla", HERE / script, *args]
    return [binary, "--vanilla", "--slave", "-f", HERE / script, "--args", *args]


def r_environment(work):
    env = {key: value for key, value in os.environ.items()
           if not key.upper().startswith(("R_", "RTOOLS"))}
    empty = work / "r-empty"
    empty.mkdir(exist_ok=True)
    env.update(R_LIBS=str(empty), R_LIBS_SITE=str(empty), R_LIBS_USER=str(empty),
               TMP=str(work), TEMP=str(work), TMPDIR=str(work))
    return env


def external_r(override):
    if override:
        return Path(override).resolve(strict=True)
    found = shutil.which("Rscript.exe")
    if found:
        return Path(found)
    root = Path(os.environ["ProgramFiles"]) / "R"
    candidates = list(root.glob("R-*/bin/x64/Rscript.exe"))
    check(candidates, "Rscript externo no encontrado. Indicar -Rscript")
    return max(candidates, key=lambda path: tuple(int(n) for n in re.findall(r"\d+", path.parents[2].name)))


def zip_config(binary):
    config = configparser.ConfigParser(interpolation=None)
    paths = (binary.parent / "env.conf", binary.parent.parent / "Resources/env.conf")
    path = next((p for p in paths if p.is_file()), None)
    check(path is not None, "env.conf no encontrado en jamovi ZIP")
    config.read(path, encoding="utf-8-sig")
    return config


def tools_environment(args, work, runtime):
    binaries = list(runtime.glob("*/bin/jamovi.exe")) + list(runtime.glob("bin/jamovi.exe"))
    binary, = binaries
    jamovi = binary.parent.parent
    r_home = jamovi / "Frameworks/R"
    base, jmv = [jamovi / "Resources/modules" / name / "R" for name in ("base", "jmv")]
    check((base / "jmvcore/DESCRIPTION").is_file() and jmv.is_dir(),
          "El ZIP no contiene las bibliotecas nativas base y jmv")
    embedded = next((p for p in (r_home / "bin/x64/Rscript.exe", r_home / "bin/Rscript.exe",
                                 r_home / "bin/x64/R.exe") if p.is_file()), None)
    check(embedded is not None, "R integrado no localizado en el ZIP")
    env = r_environment(work)
    integrated = command(r_command(embedded, "entorno.R", "integrado"), env=env)
    check(integrated.startswith("4.5."), "El JMO de dependencias auditado requiere R 4.5 x64 UCRT")
    rscript = external_r(args.rscript)
    external, jmvtools, node, compiler = command(
        r_command(rscript, "entorno.R", "compilador"),
        env={k: v for k, v in env.items() if k not in ("R_LIBS", "R_LIBS_USER", "R_LIBS_SITE")}
    ).splitlines()
    check(external.startswith("4.5."), "Seleccionar R externo 4.5 x64 UCRT")
    key = "RTOOLS45_HOME"
    tools = Path(args.rtools or os.environ.get(key) or "C:/rtools45").resolve(strict=True)
    gcc, = sorted(tools.glob("*/bin/gcc.exe"))
    make = tools / "usr/bin/make.exe"
    env[key] = str(tools)
    env["PATH"] = os.pathsep.join(map(str, (gcc.parent, make.parent, env["PATH"])))
    gcc_version = command([gcc, "--version"], env=env).splitlines()[0]
    make_version = command([make, "--version"], env=env).splitlines()[0]
    config = zip_config(binary)
    version_path = config.get("ENV", "JAMOVI_VERSION_PATH", fallback="")
    versions = [binary.parent / version_path] if version_path else [
        jamovi / "Resources/jamovi/version", jamovi / "Resources/version"]
    version = next((path.read_text(encoding="utf-8-sig").strip()
                    for path in versions if path.is_file()), "")
    check(re.fullmatch(r"\d+\.\d+\.\d+(?:\.\d+)?", version), "Versión del ZIP no reconocida")
    identities = {"jamovi": version, "R_integrado": integrated, "R_externo": external,
                  "jmvtools": jmvtools, "gcc": gcc_version, "make": make_version,
                  "Rscript_sha256": digest(rscript), "node_sha256": digest(Path(node)),
                  "compilador_sha256": digest(Path(compiler)), "gcc_sha256": digest(gcc),
                  "make_sha256": digest(make)}
    return identities, (binary, embedded, base, jmv, Path(node), Path(compiler), env)


def inputs(args):
    if not args.entradas:
        return {}, {}
    manifests = [line.split(maxsplit=1) for line in
                 (args.entradas / "SHA256SUMS").read_text(encoding="utf-8-sig").splitlines()]
    originals = {}
    for value, path in manifests:
        name = PurePosixPath(path.lstrip("*").replace("\\", "/")).name
        check(name not in originals and name in CASES, f"Entrada Windows inesperada: {name}")
        originals[name] = (args.entradas / name, value.lower())
    check(originals.keys() == CASES, "SHA256SUMS debe identificar los siete OMV definitivos")
    returns = {}
    data = json.loads(args.inventario_retorno.read_text(encoding="utf-8-sig"))
    evidence = args.inventario_retorno.resolve().parent.parent
    for name in RETURNS:
        record = data[name]
        omv = (evidence / record["copia"]).resolve(strict=True)
        check(record["status_linux"] == "PASS" and record["clasificacion"] == "retorno"
              and omv.is_relative_to(evidence) and omv.name ==
              name.replace("_Windows", "_Retorno_Linux"), f"Retorno inválido para {name}")
        returns[name] = (omv, record["sha256"].lower())
    for name, (omv, expected) in (*originals.items(), *returns.items()):
        check(digest(omv) == expected, f"SHA-256 incorrecto: {name}")
    return originals, returns


class Journal:
    def __init__(self, path, identity):
        self.path = path
        self.identity = identity
        self.report = path / "RESUMEN.json"
        if self.report.exists():
            previous = json.loads(self.report.read_text(encoding="utf-8"))
            check(previous["identidad"] == identity, "Cambió la identidad; elegir una salida nueva")
            self.stages = previous["etapas"]
        else:
            self.stages = {name: {"status": "PENDING"} for name in STAGES}
        self.record()

    def record(self):
        json_record(self.report, {"identidad": self.identity, "etapas": self.stages,
                                  "aceptacion_manual_windows": "PENDING"})

    def run(self, name, action):
        state = self.stages[name]
        if state.get("invalidado"):
            return None
        if state["status"] == "PASS":
            valid = all((self.path / rel).is_file() and digest(self.path / rel) == sha
                        for rel, sha in state["artefactos"].items())
            if valid:
                return self.path / state["intento"]
            state.update(status="FAIL", invalidado=True,
                         error="Evidencia PASS alterada: elegir una salida nueva")
            self.record()
            return None
        folder = self.path / name
        folder.mkdir(parents=True, exist_ok=True)
        out = Path(tempfile.mkdtemp(prefix="intento-", dir=folder))
        state = {"status": "PASS", "intento": out.relative_to(self.path).as_posix()}
        try:
            action(out)
        except Exception as error:
            state.update(status="FAIL", error=str(error))
        state["artefactos"] = {p.relative_to(self.path).as_posix(): digest(p)
                              for p in sorted(out.rglob("*")) if p.is_file()}
        self.stages[name] = state
        self.record()
        print(f"{state['status']} {name}", flush=True)
        return out if state["status"] == "PASS" else None


@contextmanager
def locked(output):
    import msvcrt
    with (output / ".lock").open("a+b") as lock:
        if lock.tell() == 0:
            lock.write(b"0")
            lock.flush()
        lock.seek(0)
        msvcrt.locking(lock.fileno(), msvcrt.LK_NBLCK, 1)
        try:
            yield
        finally:
            lock.seek(0)
            msvcrt.locking(lock.fileno(), msvcrt.LK_UNLCK, 1)


def build(commit, cache, work, identity, toolchain, out):
    binary, _, _, _, node, compiler, env = toolchain
    source = work / "source"
    source.mkdir()
    zipped = work / "source.zip"
    command(["git", "archive", "--format=zip", "-o", zipped, commit], cwd=ROOT)
    extract(zipped, source)
    libraries = source / "build" / f"R{identity['R_integrado']}-x64-win64"
    extract(cache, libraries, ("saRa", "R"), ("saRa", "R", "saRa"))
    check((libraries / "lmom/DESCRIPTION").is_file(), "Caché nativa de lmom ausente")
    jmo = out / "saRa-win-x64.jmo"
    command([node, compiler, "--build", ".", "--home", binary.parent.parent, "--jmo", jmo,
             "--build-hash", commit, "--skip-deps", "--skip-remotes",
             "--assume-app-version", identity["jamovi"]], cwd=source, env=env,
            log=out / "compilacion.log")
    with ZipFile(jmo) as archive:
        check("saRa/R/saRa/DESCRIPTION" in archive.namelist(), "JMO sin paquete saRa compilado")
    json_record(out / "build.json", {"commit": commit, "jmo_sha256": digest(jmo)})


def audit(jmo, module, tools, out):
    binary, embedded, base, jmv, _, _, build_env = tools
    env = {key: value for key, value in build_env.items() if not key.startswith("RTOOLS")}
    system = Path(os.environ["SystemRoot"])
    env["PATH"] = os.pathsep.join(map(str, (embedded.parent, binary.parent, system / "System32", system)))
    extract(jmo, module, ("saRa",))
    library = module / "R"
    dlls = inventory(library)
    json_record(out / "dll.json", dlls)
    check(dlls and all(row["status"] == "PASS" for row in dlls), "DLL incompatibles o ausentes")
    csv_path = out / "dependencias.csv"
    rows = []
    try:
        command(r_command(embedded, "auditar.R", library, base, jmv, csv_path),
                env=env, log=out / "dependencias.log")
    finally:
        if csv_path.is_file():
            with csv_path.open(encoding="utf-8", newline="") as file:
                rows = list(csv.DictReader(file))
            json_record(out / "dependencias.json", rows)
    check(csv_path.is_file() and rows and all(row["status"] == "PASS" for row in rows),
          "Auditoría de carga incompleta")


def configure_gui(binary):
    # Confirm the extracted ZIP actually searches its own Resources/modules.
    config = zip_config(binary)
    root = binary.parent.parent / "Resources/modules"
    dirs = config.get("ENV", "JAMOVI_MODULES_PATH").split(";")
    check(root.resolve() in {(binary.parent / path).resolve() for path in dirs if path},
          "El ZIP no busca módulos en Resources/modules")
    files = list(binary.parent.parent.rglob("jamovi_pb2.py"))
    path, = [file for file in files if file.parent.name == "server"]
    import importlib.util
    spec = importlib.util.spec_from_file_location("jamovi_pb2", path)
    pb = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(pb)
    return pb


def is_dropbox(path):
    return any(part.casefold().startswith("dropbox") for part in path.parts)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--commit", required=True)
    for name in ("jamovi-zip", "jmo-dependencias", "salida", "entradas", "inventario-retorno"):
        parser.add_argument(f"--{name}", type=Path, required=name in ("jamovi-zip", "jmo-dependencias", "salida"))
    parser.add_argument("--rscript")
    parser.add_argument("--rtools")
    parser.add_argument("--cuenta-validacion")
    args = parser.parse_args()
    check(os.name == "nt" and sys.version_info >= (3, 11), "Requiere Windows y Python 3.11+")
    check(re.fullmatch(r"[a-f0-9]{40}", args.commit)
          and command(["git", "rev-parse", f"{args.commit}^{{commit}}"], cwd=ROOT) == args.commit,
          "Indicar un SHA completo disponible en la copia Git")
    check(not args.salida.resolve().is_relative_to(ROOT), "La salida no puede estar en el checkout")
    work_root = (Path(os.environ["LOCALAPPDATA"]) / "saRa-audit").resolve()
    check(not is_dropbox(work_root) and not work_root.is_relative_to(ROOT),
          "El directorio temporal debe estar fuera de Dropbox y del checkout")
    work_root.mkdir(parents=True, exist_ok=True)
    output = args.salida.resolve()
    output.mkdir(parents=True, exist_ok=True)
    with locked(output), tempfile.TemporaryDirectory(prefix="win-", dir=work_root) as tmp:
        work = Path(tmp)
        runtime = work / "jamovi"
        try:
            check(digest(args.jmo_dependencias) == CACHE_SHA,
                  "Usar el JMO Windows auditado del checkpoint")
            check(bool(args.entradas) == bool(args.inventario_retorno),
                  "Se necesitan entradas e inventario de retorno para 9D")
            originals, returns = inputs(args)
            if originals:
                account = command(["whoami.exe"]).casefold()
                check(args.cuenta_validacion and account == args.cuenta_validacion.casefold(),
                      "Ejecutar 9D en la cuenta Windows de validación, distinta de la habitual")
                check(not (Path(os.environ["APPDATA"]) / "jamovi/modules/saRa").exists(),
                      "La cuenta de validación ya tiene saRa instalado")
            zip_sha = digest(args.jamovi_zip)
            extract(args.jamovi_zip, runtime)
            config, toolchain = tools_environment(args, work, runtime)
        except (BadZipFile, KeyError, OSError, ValueError, RuntimeError) as error:
            failure = Path(tempfile.mkdtemp(prefix="entorno-fallido-", dir=output))
            status = {name: {"status": "PENDING"} for name in STAGES}
            status["entorno"] = {"status": "FAIL", "error": str(error)}
            json_record(failure / "RESUMEN.json", {"commit": args.commit, "etapas": status,
                                                 "aceptacion_manual_windows": "PENDING"})
            raise
        identity = {**config, "commit": args.commit, "zip": zip_sha,
                    "cache": CACHE_SHA, "python": sys.version.split()[0],
                    "codigo": {path.relative_to(ROOT).as_posix(): digest(path)
                               for path in [*HERE.glob("*.py"), *HERE.glob("*.R"),
                                            HERE.parent / "intercambio_omv.py",
                                            ROOT / "ejecutar_windows.ps1", *[
                                                ROOT / "tests/gui/e2e" / name for name in
                                                ("bivariate.py", "cdp.py", "desktop.py", "omv.py",
                                                 "run.py", "run_bivariate.py")]]},
                    "entradas": {name: sha for name, (_, sha) in originals.items()},
                    "retornos": {name: sha for name, (_, sha) in returns.items()}}
        journal = Journal(output, identity)
        if journal.run("entorno", lambda out: json_record(out / "entorno.json", config)) is None:
            return 1
        built = journal.run("compilacion", lambda out: build(
            args.commit, args.jmo_dependencias, work, config, toolchain, out))
        if built is None:
            return 1
        jmo = built / "saRa-win-x64.jmo"
        binary = toolchain[0]
        module = binary.parent.parent / "Resources/modules/saRa"
        native = journal.run("dependencias", lambda out: audit(jmo, module, toolchain, out))
        if native is None:
            return 1
        if originals:
            if not module.exists():
                extract(jmo, module, ("saRa",))
            try:
                pb = configure_gui(binary)
            except Exception as error:
                pending = Path(tempfile.mkdtemp(prefix="gui-pendiente-", dir=output))
                json_record(pending / "gui.json", {"status": "PENDING", "motivo": str(error)})
                print(f"PENDING validación 9D: {error}", file=sys.stderr)
                return 2
            launch = desktop_windows(binary)
            for name in sorted(REPAIR):
                journal.run(f"recalculo/{name}", lambda out: validate(
                    originals[name][0], module, work, out, pb, launch, repair=True))
            for name, (source, _) in sorted(returns.items()):
                journal.run(f"retorno/{name}", lambda out: validate(
                    source, module, work, out, pb, launch, repair=False))
            for name, (source, _) in sorted(originals.items()):
                journal.run(f"superioridad/{name}", lambda out: superiority(
                    source, module, work, out, pb, launch))
        return int(any(state["status"] == "FAIL" for state in journal.stages.values()))


if __name__ == "__main__":
    try:
        sys.exit(main())
    except (BadZipFile, KeyError, OSError, ValueError, RuntimeError) as error:
        print(f"FAIL: {error}", file=sys.stderr)
        sys.exit(1)
