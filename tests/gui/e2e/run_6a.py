"""Check 6A result titles and unchanged ordinal/Wilcoxon oracles in jamovi."""

import argparse
from pathlib import Path

import bivariate
from desktop import desktop, until
from omv import make_fixture
from run import write_json
from run_bivariate import catalog, module_identity, snapshot
from scenarios import contingency_cases, require
import wilcoxon

LOCALES = ("en", "es", "ca")
ORDINAL_LABELS = {
    "Goodman-Kruskal's γ": "Goodman–Kruskal γ",
    "Somers' d (rows)": "Somers’ d (rows)",
    "Somers' d (columns)": "Somers’ d (columns)",
    "Somers' d (symmetric)": "Somers’ d (symmetric)",
}
PLOT_TITLES = {"barplot": "Bar Plot", "alluvial": "Alluvial Plot"}
WILCOXON_CAPTIONS = ("Wilcoxon T Test and Effect Sizes", "Median Confidence Intervals",
                     "Hodges-Lehmann Confidence Intervals", "Variable Descriptives")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("module", "archive", "output"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--build", required=True, help="Full Git hash recorded in the JMO")
    parser.add_argument("--locale", choices=LOCALES, action="append")
    args = parser.parse_args()
    output = args.output.resolve()
    require(not output.is_relative_to(Path(__file__).resolve().parents[3]),
            "Use an evidence directory outside the checkout")
    identity = module_identity(args.module, args.archive)
    require(identity["build"] == args.build, "JMO build-hash matches the review checkpoint")
    output.mkdir()
    write_json(output / "identity.json", identity)
    profile = Path.home() / ".local/share/saRa-validation"
    profile.mkdir(mode=0o700, parents=True, exist_ok=True)
    case = next(case for case in contingency_cases() if case["analysis"] == "bivord")
    summary = {}
    for locale in args.locale or LOCALES:
        messages = catalog(args.module, locale)
        for analysis, filename, fixture in (
                ("bivord", "ordinal.omv", lambda path: make_fixture(path, locale, constant=True)),
                ("wilcoxT", "paired.csv", wilcoxon.make_wilcoxon_fixture)):
            key = f"{locale}-{analysis}"
            folder = output / key
            folder.mkdir()
            labels = ORDINAL_LABELS if analysis == "bivord" else {}

            def tr(text):
                value = labels.get(text, text)
                return messages.get(value, [value])[0] or value

            try:
                with desktop(args.module, locale, fixture, filename, profile_parent=profile,
                             logs=folder / key) as gui:
                    until(lambda: gui.locale() == locale, "Configured language")

                    def capture(stage, context, state, targets, **kwargs):
                        record = snapshot(gui, folder / stage, context, state, targets, stage, **kwargs)
                        write_json(folder / f"{stage}.json", record)

                    if analysis == "bivord":
                        bivariate.scenario(gui, case, tr, capture, ordinal_association=True,
                                           acceptance=True, result_labels=PLOT_TITLES)
                    else:
                        wilcoxon.scenario(gui, tr, capture, acceptance=True, captions=WILCOXON_CAPTIONS)
                summary[key] = {"status": "PASS"}
            except (AssertionError, RuntimeError, OSError, ValueError) as error:
                summary[key] = {"status": "FAIL", "reason": str(error)}
            print(key, summary[key]["status"], flush=True)
            write_json(output / "report.json", summary)
    return int(any(record["status"] == "FAIL" for record in summary.values()))


if __name__ == "__main__":
    raise SystemExit(main())
