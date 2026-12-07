"""Resumable Linux validation for the Spanish and Catalan linguistic audit."""

from collections import Counter
import json
from pathlib import Path
import re
import runpy
import signal
import subprocess
import sys

HERE = Path(__file__).resolve().parent
six_d = runpy.run_path(str(HERE.parent / "6d/validate_6d.py"))
six_c = six_d["six_c"]
previous = six_c["previous"]

REFERENCE = "a3371562165501889ebd90819773cbc31c22aea9"
LOT = "7-8"
OLD_KEY = "perform Mann-Whitney's U t-tests."
NEW_KEY = "perform the Mann–Whitney U test."
HELP_FILE = Path("jamovi/umw.a.yaml")
INVENTORY = Path("docs/development/PHASE_7_8_INVENTORY.json")
LOCALES = previous.LOCALES[1:]
CATALOGUES = {locale: Path(f"jamovi/i18n/{locale}.po") for locale in LOCALES}
TOKENS = re.compile(
    r"\{[^{}\n]+\}|\$[A-Za-z_]\w*|</?[A-Za-z][^<>]*>|"
    r"Pr\([^()]+\)|f\(x\)|%(?:%|[sdif])|\\[^\s]|\n"
)


def tokens(value):
    return Counter(token.replace(" ", "") if token.startswith("Pr(") else token
                   for token in TOKENS.findall(value))


def contract(base_message, message, key):
    previous.require(tokens(base_message) == tokens(message), f"Protected content changed: {key}")
    percent = r"(?:\{[^{}\n]+\}|\d+)\s*%"
    previous.require(Counter(item.replace(" ", "") for item in re.findall(percent, base_message))
                     == Counter(item.replace(" ", "") for item in re.findall(percent, message)),
                     f"Percentage format changed: {key}")


def static_contracts(candidate, read_base):
    inventory = json.loads((candidate / INVENTORY).read_text())
    oracle = json.loads((candidate / "scripts/7-8/terminology.json").read_text())
    previous.require(inventory.keys() == CATALOGUES.keys(), "Inventory locales differ")
    base_yaml = read_base(HELP_FILE)
    previous.require(base_yaml.count(OLD_KEY) == 1
                     and (candidate / HELP_FILE).read_text() == base_yaml.replace(OLD_KEY, NEW_KEY),
                     "Mann–Whitney help is the only allowed YAML edit")
    translations = {}
    counts = {}
    for locale, path in CATALOGUES.items():
        old = read_base(path)
        # Parse both files with the same duplicate-key guard.
        before = previous.parse_po(old, str(path))
        after = previous.po_entries(candidate / path)
        previous.require(len(before) == len(after) == 593
                         and before.keys() - after.keys() == {OLD_KEY}
                         and after.keys() - before.keys() == {NEW_KEY},
                         f"Unexpected key coverage in {locale}")
        changes = {}
        for key, message in after.items():
            previous.require(message.strip(), f"{locale}: blank translation: {key}")
            old_key = OLD_KEY if key == NEW_KEY else key
            base_message = before[old_key]
            contract(base_message, message, key)
            if message != base_message or key != old_key:
                changes[key] = (old_key, base_message, message)
        for key, glossary in oracle.items():
            previous.require(after.get(key) == glossary[locale],
                             f"{locale}: {key} must read {glossary[locale]!r}")
        previous.check_terminology(locale, after)
        entries = inventory[locale]
        recorded = {e["clave"]: (e.get("clave_anterior", e["clave"]), e["anterior"], e["nueva"])
                    for e in entries}
        previous.require(len(entries) == len(recorded) and changes == recorded
                         and all(entry["motivo"].strip() for entry in entries),
                         f"{locale}: inventory differs from catalogue changes")
        translations[locale] = after
        counts[locale] = {"keys": len(after), "changed": len(changes)}
    previous.require(translations["es"].keys() == translations["ca"].keys(), "Locale keys differ")
    return translations, counts


def read_base(path):
    return subprocess.check_output(
        ["git", "-C", previous.ROOT, "show", f"{REFERENCE}:{path}"], text=True, encoding="utf-8")


class Validation(six_d["Validation"]):
    def source_contracts(self, out):
        changed = set(previous.git("diff", "--name-only", self.reference, self.product, "--",
                                   "R", "jamovi", "data", "DESCRIPTION", "NAMESPACE").splitlines())
        previous.require(changed == {str(path) for path in (*CATALOGUES.values(), HELP_FILE)},
                         "Unexpected application changes")
        _, counts = static_contracts(previous.ROOT, read_base)
        previous.json_record(out / "catalogues.json", counts)

    def prepare(self, out):
        tree = previous.archive_source(self.product, self.work / "preparation")
        expected, _ = static_contracts(tree, read_base)
        r_files = previous.manifest(tree / "R")
        self.cmd(["Rscript", "--vanilla", "-e",
                  "stopifnot(jmvtools::prepare()==0L); stopifnot(jmvtools::i18nUpdate()==0L)"],
                 out / "prepare.log", cwd=tree)
        previous.require(previous.manifest(tree / "R") == r_files, "Native preparation changed R")
        for locale, path in CATALOGUES.items():
            previous.require(previous.po_entries(tree / path) == expected[locale],
                             f"{locale}: native extraction differs from the reviewed catalogue")
        previous.json_record(out / "build-files.json", previous.manifest(tree / "build"))

    def contracts(self, out):
        expected, _ = static_contracts(previous.ROOT, read_base)
        module = self.module()
        for locale in LOCALES:
            actual = {key: values[0] for key, values in six_d["catalog"](module, locale).items() if key}
            previous.require(actual == expected[locale], f"{locale}: compiled catalogue differs")
        options = previous.compiled_options(module / "ui/umw.js")
        previous.require(options["mwu"]["description"]["ui"].strip() == NEW_KEY,
                         "Compiled Mann–Whitney help does not match the reviewed English")
        previous.json_record(out / "ayudas-y-etiquetas.json",
                             {"en": NEW_KEY, **{lang: expected[lang][NEW_KEY] for lang in LOCALES}})

    def numeric(self, out):
        super().numeric(out)
        for label, ref in (("base", self.reference), ("candidato", self.product)):
            self.cmd(["Rscript", "--vanilla", previous.SCRIPTS / "numeric.R",
                      self.work / label, out / f"tables-{label}.rds"],
                     out / f"tables-{label}.log", cwd=self.work / label)
        self.cmd(["Rscript", "--vanilla", previous.ROOT / "scripts/5f/compare.R",
                  out / "tables-base.rds", out / "tables-candidato.rds"],
                 out / "tables-comparison.log")

    def targeted_gui(self, analysis, locale, out):
        if analysis in ("contvars", "discvars"):
            super().gui(analysis, locale, out)
        elif analysis in ("umw", "numSummary"):
            previous.Validation.gui(self, analysis, locale, out)
        else:
            six_c["Validation"].gui(self, analysis, locale, out)

    def units(self):
        yield LOT, "catalogos-fuente", self.source_contracts
        yield LOT, "preparacion-nativa", self.prepare
        yield LOT, "build", self.build
        yield LOT, "catalogos-compilados", self.contracts
        yield LOT, "equivalencia-numerica", self.numeric
        for locale in previous.LOCALES:
            for analysis in ("numSummary", "umw", "testnorm", "wilcoxT", "contvars", "discvars"):
                yield LOT, f"{locale}-{analysis}", (
                    lambda out, a=analysis, l=locale: self.targeted_gui(a, l, out))


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, lambda *_: signal.raise_signal(signal.SIGINT))
    try:
        previous.main(lot=LOT, reference=REFERENCE, product=None, validation_type=Validation)
    except KeyboardInterrupt:
        print("Interrumpido. Repite el comando para reanudar.", file=sys.stderr)
        sys.exit(130)
