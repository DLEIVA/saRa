"""Independent ordinal oracle and plot resource checks for 5B.3."""

import base64
from itertools import combinations
import json
import math

from desktop import PAINT, until
from scenarios import require


INDICES = ("Goodman-Kruskal's γ", "Kendall's τ-a", "Kendall's τ-b",
           "Kendall's τ-c", "Somers' d (rows)", "Somers' d (columns)",
           "Somers' d (symmetric)", "Wilson's e")
PLOTS = {"barplot": "Bar plot", "heatmap": "Heatmap", "alluvial": "Alluvial plot"}
UNDEFINED = ("Statistic is undefined because its denominator is zero "
             "(constant variable or no comparable pairs)")


def association_reference(pairs, rows, columns):
    ranks = [(rows.index(row), columns.index(col)) for row, col in pairs
             if row in rows and col in columns]
    concordant = discordant = ties_row = ties_col = ties_both = 0
    for (a, b), (c, d) in combinations(ranks, 2):
        direction = (a - c) * (b - d)
        concordant += direction > 0
        discordant += direction < 0
        ties_row += a == c
        ties_col += b == d
        ties_both += a == c and b == d
    n = len(ranks)
    q = min(len(rows), len(columns))
    difference = concordant - discordant
    comparable = concordant + discordant
    row_margin = comparable + ties_row - ties_both
    col_margin = comparable + ties_col - ties_both
    all_pairs = math.comb(n, 2)
    numerators = (difference, difference, difference, 2 * q * difference,
                  difference, difference, difference, difference)
    denominators = (comparable, all_pairs, math.sqrt(row_margin * col_margin),
                    n * n * (q - 1), row_margin, col_margin,
                    (row_margin + col_margin) / 2, all_pairs - ties_both)
    return ((concordant, discordant, ties_row, ties_col, ties_both),
            tuple(num / den if den else None for num, den in zip(numerators, denominators)))


def check_association(state, row, col, counts, indices, tr):
    desc = next(entry for entry in state["tables"] if entry["id"] == "ZGVzYw==")
    association = next(entry for entry in state["tables"] if entry["id"] == "YXNvY2luZA==")
    labels = [tr("Concordant pairs"), tr("Discordant pairs"),
              tr("Ties in {variable}").replace("{variable}", row),
              tr("Ties in {variable}").replace("{variable}", col),
              tr("Ties in {rowVariable} and {columnVariable}")
              .replace("{rowVariable}", row).replace("{columnVariable}", col)]
    require(desc["rows"] == [[label, str(count)] for label, count in zip(labels, counts)],
            f"Localized ordinal pair counts: {desc['rows']}")
    require([label for label, _ in association["rows"]] == [tr(label) for label in INDICES],
            f"Localized association labels: {association['rows']}")
    footers = " ".join(cell for line in association["footer"] for cell in line)
    for (label, text), value in zip(association["rows"], indices, strict=True):
        if value is None:
            marker = text.removeprefix("NaN").strip()
            require(text.startswith("NaN") and marker and
                    marker in footers and tr(UNDEFINED) in footers,
                    f"Missing localized undefined note for {label}: {text!r}, {footers!r}")
        else:
            require(math.isclose(float(text.replace("−", "-")), value, rel_tol=0, abs_tol=.000500001),
                    f"Association {label}: {text}, reference {value}")
    require(bool(association["footer"]) == any(value is None for value in indices),
            "Undefined-statistic notes are present only for the constant-variable result")


def plot_node(plot):
    selector = f".jmv-results-image-image[data-address={json.dumps(plot)}]"
    return f"document.querySelector({json.dumps(selector)})"


def plot_source(gui, context, plot):
    return gui.js(f"{plot_node(plot)}?.style.backgroundImage || null", context)


def ready_plot(gui, context, plot, previous):
    """Wait for a new current background, successful decode, and the next paint frames."""
    node = plot_node(plot)
    prior = json.dumps(previous)
    return gui.js(f"""(async () => {{
        const node = {node};
        const source = node?.style.backgroundImage;
        if (!source || source === {prior} || !node.closest('jmv-results-image')
            .checkVisibility({{checkOpacity:true, checkVisibilityCSS:true}})) return null;
        const url = new URL(source.slice(5, -2), location.href);
        if (url.origin !== location.origin) throw new Error('Unexpected image origin');
        const image = new Image();
        image.src = url.href;
        try {{ await image.decode(); }} catch {{ return null; }}
        await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
        if (node !== {node} || node.style.backgroundImage !== source) return null;
        const response = await fetch(url);
        if (!response.ok || response.headers.get('content-type')?.split(';')[0] !== 'image/png')
            throw new Error('Invalid plot response');
        const bytes = new Uint8Array(await response.arrayBuffer());
        let binary = '';
        for (const byte of bytes) binary += String.fromCharCode(byte);
        return {{source, png: btoa(binary), size: [image.naturalWidth, image.naturalHeight]}};
    }})()""", context)


def capture_plot(gui, context, plot, previous, title):
    def finished():
        asset = ready_plot(gui, context, plot, previous)
        if asset and gui.js(PAINT, context):
            return asset
        return None

    value = until(finished, f"Plot {plot} did not finish painting")
    require(all(size > 0 for size in value["size"]), "Decoded plot dimensions")
    if title is not None:
        require(gui.js(f"{plot_node(plot)}.closest('jmv-results-image')"
                       ".querySelector('h2').innerText.trim()", context) == title,
                f"Localized plot title: {title}")
    return value, base64.b64decode(value["png"], validate=True)
