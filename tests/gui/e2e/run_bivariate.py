"""Compare the same GUI-2 scenarios on two verified module builds."""

import argparse
import json
from pathlib import Path
import re
import shutil
import signal
from zipfile import BadZipFile, ZipFile

from PIL import Image, ImageDraw

from bivariate import scenario
from desktop import PAINT, TABLES, desktop, until
from equivalence import visual_difference
from omv import make_fixture, read_fixture
from ordinal import plot_node, plot_source
from run import sha256, terminate, write_json
from scenarios import contingency_cases, require
import wilcoxon


LOCALES = ("en", "es", "ca")
TILING = "jmv-results-table table caption, jmv-results-table table tr"
RESET = """(() => {
    window.scrollTo(0,0);
    for (const node of document.querySelectorAll('body *')) {
        if (node.scrollTop || node.scrollLeft) node.scrollTo(0,0);
    }
    return new Promise(resolve => requestAnimationFrame(() =>
        requestAnimationFrame(() => resolve(true))));
})()"""


def module_identity(directory, archive):
    match = re.search(r"^build-hash:\s*([0-9a-f]+)$",
                      (directory / "jamovi.yaml").read_text(), re.MULTILINE)
    require(match, "Module build-hash metadata")
    files = {path.relative_to(directory).as_posix(): sha256(path)
             for path in sorted(directory.rglob("*")) if path.is_file()}
    with ZipFile(archive) as source:
        from hashlib import sha256 as digest
        archived = {name.removeprefix("saRa/"): digest(source.read(name)).hexdigest()
                    for name in source.namelist() if name.startswith("saRa/") and
                    not name.endswith("/")}
    require(files == archived, f"Module files match the {match[1]} archive")
    return {"build": match[1], "archive_sha256": sha256(archive), "module_files": files}


def catalog(directory, locale):
    if locale == "en":
        return {}
    path, = directory.glob(f"R/saRa/i18n/{locale}.json")
    return json.loads(path.read_text(encoding="utf-8"))["locale_data"]["messages"]


def viewport(gui):
    return gui.js("[innerWidth, innerHeight, devicePixelRatio, visualViewport.scale]")


def snapshot(gui, path, context, state, targets, stage, plot=None, images=(), tile_tables=False):
    opt, _ = gui.options()
    for frame in (opt, context, None):
        gui.js(RESET, frame)
    gui.cdp.request("Input.dispatchMouseEvent", {"type": "mouseMoved", "x": 1150, "y": 110}, gui.page)
    gui.js(RESET)
    until(lambda: gui.js(PAINT, context), "Paint after resetting scroll")
    measured = viewport(gui)
    require(measured == [1280, 800, 1, 1], f"Unexpected viewport or scale: {measured}")
    geometry = gui.js("""[...document.querySelectorAll('jmv-results-table')]
        .map(node => {
            const rect = node.getBoundingClientRect();
            return {id: node.dataset.name, visible: !!node.querySelector('table')?.getClientRects().length,
                box: [rect.x, rect.y, rect.width, rect.height]};
        })""", context)
    assets = []
    plots = [plot] if plot else images
    for index, (name, asset, content) in enumerate(plots):
        size = asset["size"]
        suffix = "-render.png" if len(plots) == 1 else f"-{index+1:02d}-render.png"
        raw = path.with_name(path.name + suffix)
        raw.write_bytes(content)
        with Image.open(raw) as image:
            image.load()
            require(list(image.size) == size, "Captured plot dimensions match the decoded image")
        assets.append({"file": raw.name, "size": size})
    if plots:
        first = plots[0][0]
        gui.js(f"{plot_node(first)}.scrollIntoView("
               "{block:'center', inline:'start', behavior:'instant'})", context)
        gui.js("new Promise(resolve => requestAnimationFrame(() => "
               "requestAnimationFrame(() => resolve(true))))", context)
        until(lambda: gui.js(PAINT, context), "Paint after scrolling to plot")
    png = path.with_suffix(".png")
    gui.cdp.screenshot(gui.page, png)
    for name, asset, _ in plots:
        require(plot_source(gui, context, name) == asset["source"],
                "Plot resource changed while capturing the viewport")
    tiles = []
    if tile_tables or stage in ("both", "constant", "recovered"):
        tiles = gui.tiled(context, TILING, path.with_name(path.name + "-table"),
                          paint_context=context)
    require(gui.state(context) == state, "DOM changed while recording the baseline geometry")
    return {"state": state, "targets": targets, "viewport": measured, "geometry": geometry,
            "scroll_origin": "plot" if plots else [0, 0],
            "png": png.name, "tiles": tiles, "assets": assets}


def save(gui, path, reader=read_fixture):
    before = gui.fixture_path.stat().st_mtime_ns
    key = {"modifiers": 2, "key": "s", "code": "KeyS", "windowsVirtualKeyCode": 83,
           "nativeVirtualKeyCode": 83}
    for action in ("keyDown", "keyUp"):
        gui.cdp.request("Input.dispatchKeyEvent", dict(key, type=action), gui.page)

    def saved():
        try:
            if gui.fixture_path.stat().st_mtime_ns == before:
                return None
            with ZipFile(gui.fixture_path) as archive:
                if not any(name.endswith("/analysis") for name in archive.namelist()):
                    return None
            return reader(gui.fixture_path)
        except (OSError, ValueError, BadZipFile):
            return None

    contents = until(saved, "jamovi did not save the opened OMV")
    shutil.copyfile(gui.fixture_path, path)
    return contents


def roundtrip(module, locale, caption, original, saved, reopened):
    with desktop(module, locale, lambda p: shutil.copyfile(saved, p), "saved.omv") as gui:
        until(lambda: gui.locale() == locale, "Reopened document language")
        context = until(gui.results_context, "Saved analysis after reopening")
        until(lambda: any(t.get("caption") == caption and "7" in t["rows"][-5]
                          for t in gui.js(TABLES, context) if len(t["rows"]) >= 5),
              "Saved data and analysis rendered after reopening")
        metadata = save(gui, reopened)
    require(metadata == read_fixture(original) == read_fixture(saved),
            "Reopened OMV retained types, levels, order, trim policy and data")
    return {"status": "pass", "metadata": metadata, "saved_sha256": sha256(saved),
            "reopened_sha256": sha256(reopened)}


def pdf(output, samples, stable_build, candidate_build):
    if not samples:
        return
    pages = []
    for case, stable, candidate in samples:
        page = Image.new("RGB", (1100, 382), "white")
        drawer = ImageDraw.Draw(page)
        drawer.text((12, 9), f"{case}    Base {stable_build} / Candidate {candidate_build}", fill="black")
        for index, file in enumerate((stable, candidate)):
            with Image.open(file) as original:
                image = original.convert("RGB")
            image.thumbnail((545, 345), Image.Resampling.LANCZOS)
            page.paste(image, (index * 550, 32))
        pages.append(page)
    pages[0].save(output, save_all=True, append_images=pages[1:], resolution=105, quality=82)


def main():
    signal.signal(signal.SIGTERM, terminate)
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("stable", "candidate", "stable-archive", "candidate-archive", "output"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--locale", choices=LOCALES, action="append")
    parser.add_argument("--analysis", choices=("bivcat", "bivord"), action="append")
    parser.add_argument("--ordinal-association", action="store_true",
                        help="Run the 5B.3 ordinal association and plot checks instead of GUI-2")
    parser.add_argument("--wilcoxon", action="store_true",
                        help="Run the Wilcoxon scenario instead of GUI-2")
    parser.add_argument("--stable-build", default="b8f0774")
    parser.add_argument("--candidate-build", default="35f5be7")
    args = parser.parse_args()
    require(not args.ordinal_association or not args.analysis or args.analysis == ["bivord"],
            "The ordinal association scenario requires bivord")
    require(not args.wilcoxon or not (args.ordinal_association or args.analysis),
            "Wilcoxon runs as its own scenario")
    output = args.output.resolve()
    require(not output.is_relative_to(Path(__file__).resolve().parents[3]),
            "Use an evidence directory outside the checkout")
    output.mkdir()
    builds = {}
    fixtures = {}
    sessions = []
    records = {}
    samples = []
    comparisons = []
    roundtrips = {}
    locale_list = args.locale or LOCALES
    fixture_suffix = "csv" if args.wilcoxon else "omv"
    for locale in locale_list:
        path = output / f"fixture-{locale}.{fixture_suffix}"
        if args.wilcoxon:
            wilcoxon.make_wilcoxon_fixture(path)
            fixtures[locale] = {"sha256": sha256(path)}
            continue
        make_fixture(path, locale, constant=args.ordinal_association)
        fixtures[locale] = {"sha256": sha256(path), "metadata": read_fixture(path)}
    cases = [case for case in contingency_cases()
             if case["analysis"] in (["bivord"] if args.ordinal_association
                                    else args.analysis or ["bivcat", "bivord"])]
    if args.wilcoxon:
        cases = [{"analysis": "wilcoxT"}]
    for name, module, archive, expected in (
            ("stable", args.stable, args.stable_archive, args.stable_build),
            ("candidate", args.candidate, args.candidate_archive, args.candidate_build)):
        builds[name] = module_identity(module, archive)
        require(builds[name]["build"] == expected, f"Requested {name} build")
        folder = output / name
        folder.mkdir()
        for locale in locale_list:
            original = output / f"fixture-{locale}.{fixture_suffix}"
            translations = catalog(args.stable, locale)

            def tr(text):
                return translations.get(text, [text])[0] or text

            for case in cases:
                prefix = f"{locale}-{case['analysis']}"
                status = {"build": expected, "case": prefix, "visual_acceptance": "pending"}
                sessions.append(status)
                saved = folder / f"{prefix}-saved.omv"
                try:
                    with desktop(module, locale, lambda p: shutil.copyfile(original, p),
                                 f"synthetic.{fixture_suffix}") as gui:
                        until(lambda: gui.locale() == locale, "Configured language")

                        def capture(stage, context, state, targets, plot=None, images=()):
                            key = f"{prefix}-{stage}"
                            tile = args.wilcoxon and stage in ("listwise", "short")
                            data = snapshot(gui, folder / key, context, state, targets, stage,
                                            plot=plot, images=images, tile_tables=tile)
                            records[name, key] = data
                            write_json(folder / f"{key}.json", data)

                        if args.wilcoxon:
                            wilcoxon.scenario(gui, tr, capture)
                        else:
                            scenario(gui, case, tr, capture, ordinal_association=args.ordinal_association)
                        if case["analysis"] == "bivcat":
                            require(save(gui, saved) == read_fixture(original),
                                    "Saved OMV retained metadata and data")
                    status.update(functional="pass", statistical="pass", linguistic="pass")
                    if case["analysis"] == "bivcat":
                        roundtrips[f"{name}-{locale}"] = roundtrip(
                            module, locale, tr("Contingency Tables"), original, saved,
                            folder / f"{prefix}-reopened.omv")
                    print(name, prefix, "PASS", flush=True)
                except (AssertionError, RuntimeError, OSError, ValueError) as error:
                    status.update(status="failed", diagnostic=str(error))
                    print(name, prefix, "FAIL", error, flush=True)

    for name, key in sorted(records):
        if name != "stable" or ("candidate", key) not in records:
            continue
        a, b = records[name, key], records["candidate", key]
        equal = all(a[field] == b[field] for field in ("state", "targets"))
        geometry_equal = all(a[field] == b[field] for field in ("geometry", "viewport", "scroll_origin"))
        result = {"case": key, "structured_identical": equal,
                  "geometry_identical": geometry_equal, "visual": []}
        matches = [(a["png"], b["png"])]
        same_coverage = ([tile["elements"] for tile in a["tiles"]] ==
                         [tile["elements"] for tile in b["tiles"]])
        result["tile_coverage_identical"] = same_coverage
        matches.extend((left["file"], right["file"]) for left, right in
                       zip(a["assets"], b["assets"], strict=True))
        if same_coverage:
            matches.extend((left["file"], right["file"]) for left, right in
                           zip(a["tiles"], b["tiles"], strict=True))
        for left, right in matches:
            images = output / "stable" / left, output / "candidate" / right
            result["visual"].append({"image": left, **visual_difference(
                *images, output / f"diff-{left}")})
        if key.endswith("-both"):
            samples.append((key, output / "stable" / a["png"], output / "candidate" / b["png"]))
            if len(matches) > 1:
                last, other = matches[-1]
                samples.append((key + " (last tile)", output / "stable" / last,
                                output / "candidate" / other))
        for left, right in zip(a["assets"], b["assets"], strict=True):
            samples.append((key, output / "stable" / left["file"],
                            output / "candidate" / right["file"]))
        comparisons.append(result)
    pdf(output / "equivalence.pdf", samples, args.stable_build, args.candidate_build)
    stage_count = len(wilcoxon.STAGES) if args.wilcoxon else 15 if args.ordinal_association else 7
    expected_states = len(locale_list) * len(cases) * stage_count
    passed = (not any(session.get("status") == "failed" for session in sessions)
              and len(comparisons) == expected_states
              and all(entry["structured_identical"] for entry in comparisons))
    if args.wilcoxon:
        passed = passed and all(v["status"] == "pixel_identical" for entry in comparisons
                                for v in entry["visual"] if v["image"].endswith("-render.png"))
    write_json(output / "equivalence.json", {"builds": builds, "fixtures": fixtures,
               "sessions": sessions, "omv_roundtrips": roundtrips, "comparisons": comparisons,
               "expected_pairs": expected_states, "structural_pass": passed,
               "visual_acceptance": "pending human or ChatGPT review"})
    write_json(output / "manifest.json", {"files": [
        {"file": path.relative_to(output).as_posix(), "sha256": sha256(path),
         "bytes": path.stat().st_size} for path in sorted(output.rglob("*")) if path.is_file()]})
    return 0 if passed else 1


if __name__ == "__main__":
    raise SystemExit(main())
