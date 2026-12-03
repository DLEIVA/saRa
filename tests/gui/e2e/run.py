"""Run GUI-1 and write an evidence bundle outside the checkout."""

import argparse
import hashlib
from html import escape
import json
from pathlib import Path
import platform
import re
import signal
import subprocess

import websocket

from desktop import desktop, until
from scenarios import (LOCALES, contingency_cases, contingency_reference,
                       numeric_fixture, numerical, require)


def write_json(path, value):
    path.write_text(json.dumps(value, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def pdf(output, images):
    from PIL import Image, ImageDraw

    pages = []
    for path in images:
        with Image.open(path) as source:
            image = source.convert("RGB")
        image.thumbnail((960, 600), Image.Resampling.LANCZOS)
        page = Image.new("RGB", (960, 634), "white")
        ImageDraw.Draw(page).text((12, 12), path.name, fill="black")
        page.paste(image, (0, 34))
        pages.append(page)
    pages[0].save(output / "visual-evidence.pdf", save_all=True, append_images=pages[1:],
                  resolution=110, quality=75)


def html_report(output, records):
    sections = []
    for record in records:
        pictures = "".join(
            f'<figure><img loading="lazy" src="{escape(tile["file"])}">'
            f'<figcaption>{escape(tile["file"])}</figcaption></figure>'
            for tile in record["images"])
        snapshot = escape(json.dumps(record["state"], ensure_ascii=False, indent=2))
        sections.append(f'<section><h2>{escape(record["case"])}</h2>'
                        f'<details><summary>DOM snapshot</summary><pre>{snapshot}</pre></details>'
                        f'{pictures}</section>')
    headings = """<!doctype html><html lang="en"><meta charset="utf-8">
<title>saRa GUI evidence</title><style>body{font:16px system-ui;margin:2rem}
img{max-width:100%;height:auto}figure{margin:1rem 0}pre{overflow:auto}</style>
<h1>saRa GUI evidence</h1>
<p>See report.json for functional, statistical and localization outcomes.
Visual review remains pending.</p>"""
    (output / "report.html").write_text(headings + "\n".join(sections) + "</html>\n",
                                      encoding="utf-8")


def terminate(signum, _frame):
    raise SystemExit(128 + signum)


def main():
    signal.signal(signal.SIGTERM, terminate)
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--module", type=Path, required=True, help="Verified installed saRa directory")
    parser.add_argument("--build", required=True, help="Expected build-hash from jamovi.yaml")
    parser.add_argument("--output", type=Path, required=True, help="New evidence directory")
    parser.add_argument("--locale", choices=LOCALES, action="append")
    parser.add_argument("--runs", type=int, default=2)
    parser.add_argument("--pdf", action="store_true", help="Export selected-state tiles using Pillow")
    args = parser.parse_args()
    output = args.output.resolve()
    checkout = Path(__file__).resolve().parents[3]
    if output.is_relative_to(checkout) or args.runs < 1:
        parser.error("Use a new evidence directory outside the checkout and at least one run")
    module = args.module.resolve()
    metadata = (module / "jamovi.yaml").read_text(encoding="utf-8")
    build = re.search(r"^build-hash:\s*([0-9a-f]+)\s*$", metadata, re.MULTILINE)
    require(build and build[1] == args.build, "Installed build metadata must match --build")
    output.mkdir()
    numeric_fixture(output / "synthetic.csv")
    fixture_hash = sha256(output / "synthetic.csv")
    cases = list(contingency_cases())
    reference = contingency_reference(cases[0]["input"], cases[0]["rows"], cases[0]["columns"])
    write_json(output / "contingency-plan.json", {"cases": cases, "reference": reference})
    records = []
    results = []
    baselines = {}
    selected_images = []

    for run in range(1, args.runs + 1):
        for locale in args.locale or LOCALES:
            prefix = f"run{run}-{locale}"
            result = {"run": run, "locale": locale,
                      "functional": "pending", "statistical": "pending",
                      "internationalization": "pending", "visual": "pending human review"}
            results.append(result)
            start = len(records)
            try:
                def capture(stage, context, state):
                    case = f"{prefix}-{stage}"
                    overview = output / f"{case}.png"
                    gui.cdp.screenshot(gui.page, overview)
                    images = [{"file": overview.name, "kind": "overview"}]
                    if stage == "selected":
                        tiles = gui.tiled(context, "jmv-results-table table caption, jmv-results-table table tr", output / f"{case}-results",
                                          paint_context=context)
                        images.extend(dict(tile, kind="table row coverage") for tile in tiles)
                        opt, _ = gui.options()
                        controls = gui.tiled(opt, "label, button, select, input[type=number], [role=option]",
                                             output / f"{case}-controls", paint_context=context)
                        images.extend(dict(tile, kind="control coverage") for tile in controls)
                        if run == 1:
                            selected_images.extend(output / tile["file"] for tile in images)
                    require(gui.state(context) == state, "DOM changed during capture")
                    records.append({"case": case, "locale": locale, "stage": stage,
                                    "build": args.build, "images": images, "state": state})
                    write_json(output / f"{case}.json", records[-1])

                with desktop(module, locale, numeric_fixture) as gui:
                    until(lambda: gui.locale() == locale, "Configured language", timeout=40)
                    numerical(gui, locale, capture)
                states = [record["state"] for record in records[start:]]
                if locale in baselines:
                    require(states == baselines[locale], "Independent run DOM mismatch")
                else:
                    baselines[locale] = states
                result.update(functional="pass", statistical="pass", internationalization="pass",
                              reproduction="pass" if run > 1 else "reference")
            except (AssertionError, RuntimeError, OSError, websocket.WebSocketException) as error:
                result.update(status="failed", diagnostic=str(error))
                print(f"{prefix}: failed: {error}", flush=True)
            else:
                print(f"{prefix}: pass", flush=True)

    write_json(output / "report.json", {"analysis": "numSummary", "build": args.build,
               "fixture_sha256": fixture_hash, "results": results, "records": records})
    html_report(output, records)
    if args.pdf and selected_images:
        pdf(output, selected_images)
    flatpak_version = subprocess.check_output(
        ["flatpak", "info", "org.jamovi.jamovi"], text=True)
    tool_metadata = re.search(r"^\s*Version:\s*(\S+)", flatpak_version, re.MULTILINE)
    write_json(output / "manifest.json", {
        "build": args.build, "python": platform.python_version(),
        "websocket_client": websocket.__version__, "fixture_sha256": fixture_hash,
        "flatpak_metadata": tool_metadata[1] if tool_metadata else "unknown",
        "files": [{"file": path.name, "bytes": path.stat().st_size, "sha256": sha256(path)}
                  for path in sorted(output.iterdir())],
    })
    return int(any(result.get("status") == "failed" for result in results))


if __name__ == "__main__":
    raise SystemExit(main())
