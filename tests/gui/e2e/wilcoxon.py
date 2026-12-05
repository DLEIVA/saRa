"""Wilcoxon GUI fixture, numeric checks and paired-variable transitions."""

from collections import Counter
import csv
from decimal import Decimal
import json
import math
from pathlib import Path
from statistics import median

from bivariate import set_control, transfer
from desktop import until
from ordinal import capture_plot, plot_node
from scenarios import require

PAIR = ("Before", "After")
OTHER = ("BeforeB", "AfterB")
ZERO = ("Before", "Equal")
SPARSE = ("Before", "Sparse")
SHORT = ("Before", "Short")
DIFFERENCES = (0, 0, 1, 1, -1, 2, -3, 4, 0, 5, -2, 1, 3, 2)
FIXTURE = {
    "Before": (*range(1, 14), None),
    "After": tuple(n + d for n, d in enumerate(DIFFERENCES, 1)),
    "BeforeB": (None, None, *range(23, 35)),
    "AfterB": tuple(20 + n + d for n, d in enumerate(reversed(DIFFERENCES), 1)),
    "Equal": (*range(1, 14), None),
    "Sparse": tuple(3 if n == 7 else None for n in range(1, 15)),
    "Short": (0, 0, 0, 0, *([None]*10)),
}
CAPTIONS = ("Wilcoxon T test and effect sizes", "Median confidence intervals",
            "Hodges-Lehmann confidence intervals", "Variable descriptives")
IDS = ("d2lsY294dHRlc3Q=", "Y2lzTWVkcHM=", "Y2lzSExwcw==", "ZGVzY3Bz")
LABELS = ("Wilcoxon T", "z statistic", "Rank-biserial correlation")
RANK_LABELS = ("Positive differences", "Negative differences", "Tied pairs")
TIED = "{n} pair(s) of values were tied"
ZERO_NOTE = "Hodges-Lehmann confidence interval is unavailable because all paired differences are zero."
SINGLE_NOTE = "Hodges-Lehmann confidence interval is unavailable because only one complete pair is available."
STAGES = ("empty", "one", "incomplete", "multiple", "listwise", "listwise-incomplete",
          "bootstrap", "removed", "restored", "zero", "sparse", "short")


def make_wilcoxon_fixture(path):
    with path.open("w", newline="", encoding="utf-8") as file:
        writer = csv.writer(file, lineterminator="\n")
        writer.writerow(FIXTURE)
        writer.writerows(zip(*FIXTURE.values(), strict=True))


def samples(pair, complete_pairs):
    variables = set(name for entry in complete_pairs for name in entry)
    return [(x, y) for i, (x, y) in enumerate(zip(*(FIXTURE[name] for name in pair), strict=True))
            if all(FIXTURE[name][i] is not None for name in variables)]


def ranks_for(values):
    differences = [x-y for x, y in values]
    magnitudes = Counter(abs(d) for d in differences if d)
    ranks = {}
    offset = 0
    for magnitude, count in sorted(magnitudes.items()):
        ranks[magnitude] = offset + (count+1)/2
        offset += count
    positive = [ranks[d] for d in differences if d > 0]
    negative = [ranks[-d] for d in differences if d < 0]
    return positive, negative, differences.count(0), magnitudes


def rank_statistics(positive, negative, zeros, magnitudes):
    n = len(positive)+len(negative)
    statistic = sum(positive)
    center = n*(n+1)/4
    variance = n*(n+1)*(2*n+1)/24 - sum(t**3-t for t in magnitudes.values())/48
    z = (statistic-center)/math.sqrt(variance)
    asymptotic_p = math.erfc(max(0, abs(statistic-center)-.5)/math.sqrt(2*variance))
    if not zeros and all(t == 1 for t in magnitudes.values()):
        possibilities = [0]
        for rank in range(1,n+1):
            possibilities += [value+rank for value in possibilities]
        tail = min(statistic, n*(n+1)/2-statistic)
        asymptotic_p = min(1, 2*sum(value <= tail for value in possibilities)/len(possibilities))
    return statistic, asymptotic_p, z, math.erfc(abs(z)/math.sqrt(2)), statistic/center-1


def numeric(text, expected):
    shown = text.split("\n", 1)[0].strip().replace("−", "-")
    if expected is None:
        require(shown in ("", "NaN", ".", "Inf", "-Inf", "∞", "-∞"),
                f"Expected an unavailable value, found {shown!r}")
        return
    if shown.startswith("<"):
        require(0 <= expected < float(shown[1:].strip()), f"{shown!r} does not cover {expected}")
        return
    number = Decimal(shown)
    unit = Decimal(1).scaleb(number.as_tuple().exponent)
    require(math.isclose(float(number), expected, rel_tol=0, abs_tol=float(unit)/2+1e-10),
            f"Displayed {shown!r}, expected {expected}")


def check_pair(tables, index, pair, values, reference, tr):
    test, med, hl, desc = tables
    w, z, effect = test["rows"][3*index:3*index+3]
    med1, med2 = med["rows"][2*index:2*index+2]
    h = hl["rows"][index]
    descriptive = desc["rows"][3*index:3*index+3]
    require(tuple(w[:2]) == tuple(descriptive[0][:2]) == pair, "Pair labels")
    require((w[2], z[0], effect[0]) == tuple(map(tr, LABELS)), "Localized statistic labels")
    pair_name = " - ".join(pair)
    require(med1[:2] == [pair_name, pair[0]] and med2[0] == pair[1] and h[0] == pair_name,
            "Median and HL pair labels")
    positive, negative, zeros, magnitudes = ranks_for(values)
    for row, ranks, label in zip(descriptive, (positive, negative, [0]*zeros), RANK_LABELS, strict=True):
        require(row[-4] == tr(label), f"Localized rank label: {row}")
        numeric(row[-3], len(ranks))
        defined = bool(ranks) and label != RANK_LABELS[2]
        numeric(row[-2], sum(ranks)/len(ranks) if defined else None)
        numeric(row[-1], sum(ranks) if defined else None)

    notes = " ".join(cell for row in test["footer"] for cell in row)
    hl_notes = " ".join(cell for row in hl["footer"] for cell in row)
    if not magnitudes:
        for cell in (w[-2], w[-1], z[1], z[2], effect[1]):
            numeric(cell, None)
        require(tr("All observations are tied") in notes and tr(ZERO_NOTE) in hl_notes,
                "Localized notes for all-zero differences")
    else:
        stats = rank_statistics(positive, negative, zeros, magnitudes)
        for cell, value in zip((w[-2], w[-1], z[1], z[2], effect[1]), stats, strict=True):
            numeric(cell, value)
        if zeros:
            text = tr(TIED).replace("{n}", str(zeros))
            require(text in notes and "\n" in w[-2], "Localized tie note and cell marker")
    for row, sample, ci in zip((med1, med2), zip(*values), reference["median"], strict=True):
        numeric(row[-3], median(sample))
        for cell, bound in zip(row[-2:], ci, strict=True):
            numeric(cell, bound)
    for cell, value in zip(h[-3:], reference["hl"], strict=True):
        numeric(cell, value)
    if reference.get("note"):
        require(tr(reference["note"]) in hl_notes, f"Localized HL note: {hl_notes}")
    if reference.get("level") is not None:
        level = f"{reference['level']*100:.8g}"
        require(tr("{ciWidth}% Confidence Interval").replace("{ciWidth}", level) in hl["header"][0],
                f"Effective HL confidence heading {hl['header'][0]}")
        if level != "95":
            expected = tr("Requested confidence level {requested}% is not reachable, {reported}% reported instead")
            require(expected.replace("{requested}", "95").replace("{reported}", level) in hl_notes,
                    f"Effective HL confidence note: {hl_notes}")


def target_pairs(gui):
    context, _ = gui.options()
    return gui.js("""(() => {
        const rows = new Map();
        for (const cell of document.querySelectorAll('.silky-variable-target [role=option]')) {
            const row = Number(cell.style.gridRowStart), col = Number(cell.style.gridColumnStart);
            if (!rows.has(row)) rows.set(row, ['', '']);
            rows.get(row)[col-1] = cell.innerText.trim();
        }
        return [...rows.entries()].sort((a,b) => a[0]-b[0]).map(e=>e[1]);
    })()""", context)


def plot_address(gui, context, pair):
    from urllib.parse import unquote
    key = json.dumps(dict(zip(("i1","i2"), pair)), ensure_ascii=False, separators=(",",":"))
    expected = f"plotsps/{key}/descps"

    def locate():
        addresses = gui.js("""[...document.querySelectorAll('.jmv-results-image-image')]
            .map(node=>node.dataset.address)""", context)
        return next((address for address in addresses if unquote(address) == expected), None)

    return until(locate, f"Wilcoxon plot node for {pair}")


def scenario(gui, tr, capture, *, acceptance=False, captions=CAPTIONS):
    reference = json.loads(Path(__file__).with_name("wilcoxon-reference.json").read_text())
    gui.open("wilcoxT")

    def checkbox(label, enabled=True):
        set_control(gui, "label", tr(label), '.querySelector("input").checked', enabled)

    def radio(name, label):
        set_control(gui, f"label:has(#{name})", tr(label), '.querySelector("input").checked', True)

    def add(name):
        transfer(gui, name, 0)

    def add_pair(pair):
        for name in pair:
            add(name)

    def remove(name):
        transfer(gui, name, 0, remove=True)

    def remove_all():
        while pairs := target_pairs(gui):
            remove(next(name for name in pairs[-1] if name))

    checkbox("Rank-biserial correlation")
    checkbox("Median confidence intervals")
    checkbox("Hodges-Lehmann (pseudo-median)")
    checkbox("Descriptive statistics")
    radio("exact", "Exact")
    previous = {}

    def record(stage, pairs=(), *, listwise=False, plots=False, method="exact", oracle=None):
        target = [list(pair) for pair in pairs]
        complete = [pair for pair in pairs if all(pair)]

        def ready(state):
            tables = {table["id"]: table for table in state["tables"]}
            if target_pairs(gui) != target:
                return False
            if not complete:
                return IDS[0] not in tables
            return all(key in tables and len(tables[key]["rows"]) == count*len(pairs)
                       for key, count in zip(IDS,(3,2,1,3)))

        context, state = gui.settle(ready)
        require(tr("Wilcoxon T Test") in state["titles"], f"Localized analysis title at {stage}")
        tables = {table["id"]: table for table in state["tables"]}
        if complete:
            require([tables[key]["caption"] for key in IDS] == list(map(tr, captions)),
                    f"Localized rebuilt table titles at {stage}")
            for index, pair in enumerate(pairs):
                if all(pair):
                    values = samples(pair, complete if listwise else [pair])
                    key = f"{method}-{len(values)}-{pair[0]}-{pair[1]}"
                    check_pair([tables[k] for k in IDS], index, pair, values, reference[key], tr)
                else:
                    desc = tables[IDS[3]]["rows"][index*3:index*3+3]
                    require(all(row[-3] in ("", ".") for row in desc), "Incomplete pair stays uncomputed")
            if oracle is not None:
                rows = tables[IDS[0]]["rows"][:len(oracle["rows"])]
                require(rows == oracle["rows"], f"F4E.4-02: incomplete pair changes listwise statistics: {stage}")
        else:
            require(IDS[0] not in tables, "F4E.4-03: test table hidden with no complete pair")
        images = []
        if plots:
            for pair in complete:
                address = plot_address(gui, context, pair)
                node = plot_node(address)
                gui.js(f"{node}.scrollIntoView({{block:'center', inline:'nearest'}})", context)
                asset, png = capture_plot(gui, context, address, previous.get(address), None)
                previous[address] = asset["source"]
                images.append((address, asset, png))
        capture(stage, context, state, target, images=images)
        return tables.get(IDS[0])

    record("empty")
    add_pair(PAIR)
    checkbox("Descriptive plots")
    base = record("one", [PAIR], plots=True)
    if acceptance:
        remove_all()
        record("removed")
        add_pair(PAIR)
        restored = record("restored", [PAIR], plots=True)
        require(restored == base, "Restored test rows and tie notes match the original pair")
        return
    checkbox("Descriptive plots", False)
    add(OTHER[0])
    record("incomplete", [PAIR,(OTHER[0],"")], oracle=base)
    add(OTHER[1])
    record("multiple", [PAIR,OTHER])
    radio("miss_listwise", "Exclude cases listwise")
    listwise = record("listwise", [PAIR,OTHER], listwise=True)
    add(SPARSE[1])
    record("listwise-incomplete", [PAIR,OTHER,(SPARSE[1],"")], listwise=True, oracle=listwise)
    remove(SPARSE[1])
    radio("boot", "Bootstrap")
    checkbox("Descriptive plots")
    record("bootstrap", [PAIR,OTHER], listwise=True, plots=True, method="boot")
    checkbox("Descriptive plots", False)
    radio("exact", "Exact")
    remove_all()
    record("removed")
    radio("miss_perAnalysis", "Exclude cases analysis by analysis")
    add_pair(PAIR)
    restored = record("restored", [PAIR])
    require(restored == base, "F4E.4-03: restored rows and notes match original pair")
    remove_all()
    add_pair(ZERO)
    record("zero", [ZERO])
    remove_all()
    add_pair(SPARSE)
    record("sparse", [SPARSE])
    remove_all()
    add_pair(SHORT)
    record("short", [SHORT])
