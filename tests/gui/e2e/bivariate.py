"""Shared desktop scenario for the stable and candidate contingency tables."""

import json
import math

from desktop import until
from ordinal import INDICES, PLOTS, association_reference, capture_plot, check_association, plot_source
from scenarios import contingency_reference, require


FREQ = "ZnJlcXM="


def table(state):
    return next((entry for entry in state["tables"] if entry["id"] == FREQ), None)


def target_state(gui):
    context, _ = gui.options()
    return gui.js("""[...document.querySelectorAll('.silky-variable-target')].map(box => ({
        label: document.getElementById(box.getAttribute('aria-labelledby'))?.innerText.trim(),
        selected: [...box.querySelectorAll('[role=option]')].map(x => x.innerText.trim())
    }))""", context)


def transfer(gui, name, axis, remove=False):
    role = ".silky-variable-target" if remove else ".silky-variable-supplier"
    if remove:
        expression = f"document.querySelectorAll({json.dumps(role)})[{axis}]"
    else:
        expression = f"document.querySelector({json.dumps(role)})"
    gui.click_option(f"[...({expression}).querySelectorAll('[role=option]')]"
                     f".find(node => node.innerText.trim() === {json.dumps(name)})")
    gui.click_option("document.querySelectorAll("
                     f"'button.jmv-variable-transfer[data-name=normal]')[{axis}]")


def set_control(gui, selector, label, property_expression, expected):
    """Use DOM activation for setup and wait for the real option state."""
    context, _ = gui.options()
    expression = (
        f"[...document.querySelectorAll({json.dumps(selector)})].find(node => "
        f"node.innerText.trim() === {json.dumps(label)} && node.getClientRects().length)"
    )
    until(lambda: gui.js(f"!!({expression})", context), f"Control available: {label}")

    def state():
        return gui.js(f"({expression}){property_expression}", context) == expected

    if not state():
        gui.js(f"({expression}).click()", context)
    until(state, f"Control state after setup: {label}")


def check_rendered_number(text, expected, metric):
    compact = "".join(text.split())
    if expected is None:
        require(compact == "NaN", f"Undefined {metric}: {text}")
        return
    if metric == "Observed":
        require(compact == str(expected), f"Observed: {text}, expected {expected}")
        return
    if metric == "Expected":
        # Expected cell counts display two decimals. The grand total can be an integer.
        require(math.isclose(float(compact), expected, rel_tol=0, abs_tol=.005000001),
                f"Expected count: {text}, reference {expected}")
        return
    require(compact.endswith("%") and math.isclose(
        float(compact[:-1]), 100 * expected, rel_tol=0, abs_tol=.050000001),
        f"{metric}: {text}, reference {100 * expected}%")


def check_table(freq, rows, columns, variable_names, pairs, metrics, tr):
    reference = contingency_reference(pairs, rows, columns)
    n = reference["total"]
    by_cell = {(cell["row"], cell["column"]): cell for cell in reference["cells"]}
    row_totals, col_totals = reference["row_totals"], reference["column_totals"]
    require(freq["caption"] == tr("Contingency Tables"), "Localized contingency caption")
    require(variable_names[1] in freq["header"][0], "Column variable label")
    require(freq["header"][-1] == [
        variable_names[0], "", *columns, tr("Total")], "Column order and localized total")
    for row_index, label in enumerate([*rows, tr("Total")]):
        is_total = row_index == len(rows)
        sums = n if is_total else row_totals[label]
        for metric_index, metric in enumerate(metrics):
            row = freq["rows"][row_index * len(metrics) + metric_index]
            require(row[:2] == [label if metric_index == 0 else "", tr(metric)],
                    f"Row heading and localized measure: {row[:2]}")
            expected = []
            for col in columns:
                if is_total:
                    values = {"Observed": col_totals[col], "Expected": col_totals[col],
                              "% within row": col_totals[col] / n, "% within column": 1,
                              "% of total": col_totals[col] / n}
                else:
                    cell = by_cell[label, col]
                    values = {"Observed": cell["observed"], "Expected": cell["expected"],
                              "% within row": cell["row_proportion"],
                              "% within column": cell["column_proportion"],
                              "% of total": cell["total_proportion"]}
                expected.append(values[metric])
            margin = {"Observed": sums, "Expected": sums, "% within row": 1,
                      "% within column": sums / n, "% of total": sums / n}
            for actual, value in zip(row[2:], [*expected, margin[metric]], strict=True):
                check_rendered_number(actual, value, metric)


def scenario(gui, case, tr, capture, ordinal_association=False, *, acceptance=False, result_labels=None):
    nominal = case["analysis"] == "bivcat"
    prefix = "Nom" if nominal else "Ord"
    row_var, col_var = (prefix + "Rows", prefix + "Cols")
    pairs, rows, columns = case["input"], case["rows"], case["columns"]
    metrics = ["Observed"] + (["Expected"] if nominal else []) + [
        "% within row", "% within column", "% of total"]
    gui.open(case["analysis"])
    set_control(gui, "button[aria-level]", tr("Cells"),
                '.getAttribute("aria-expanded")', "true")
    cell_controls = ["Observed counts"] + (["Expected counts"] if nominal else []) + [
        "Row", "Column", "Total"]
    for option in cell_controls:
        set_control(gui, "label", tr(option), '.querySelector("input").checked', True)
    def expand(group, expanded):
        set_control(gui, "button[aria-level]", tr(group),
                    '.getAttribute("aria-expanded")', str(expanded).lower())

    expand("Statistics", ordinal_association)
    expand("Plots", False)
    if ordinal_association:
        for index in INDICES:
            set_control(gui, "label", tr(index), '.querySelector("input").checked', True)

    def capture_step(stage, row=None, col=None):
        expected_targets = {"Rows": [row] if row else [], "Columns": [col] if col else []}
        complete = row is not None and col is not None
        row_levels, col_levels, observations = rows, columns, pairs
        if row == col_var:
            row_levels, col_levels = columns, rows
            observations = [(b, a) for a, b in pairs]
        if col == "OrdConstant":
            col_levels = ["Constant"]
            observations = [(a, "Constant") for a, _ in pairs]

        def ready(state):
            selected = target_state(gui)
            if selected != [{"label": tr(axis), "selected": values}
                            for axis, values in expected_targets.items()]:
                return False
            freq = table(state)
            if complete:
                return (freq and len(freq["rows"]) == (len(row_levels) + 1) * len(metrics) and
                        col in freq["header"][0] and row in freq["header"][-1] and
                        freq["rows"][-len(metrics)][-1] == "7" and
                        len(state["tables"]) >= 2 and
                        all(table_data["rows"] and all(line[-1] not in ("", ".")
                            for line in table_data["rows"]) for table_data in state["tables"]))
            if nominal:
                return not state["tables"]
            return (freq and freq["header"] == [[tr("Total")]] and bool(freq["rows"]) and
                    all(line == ["."] for line in freq["rows"]) and
                    all(line[-1] == "." for entry in state["tables"]
                        if entry["id"] != FREQ for line in entry["rows"]))

        context, state = gui.settle(ready)
        title = tr("Categorical Data" if nominal else "Ordinal Data")
        require(title in state["titles"], f"Localized analysis title: {state['titles']}")
        for group, expanded in (("Cells", "true"), ("Statistics", str(ordinal_association).lower()), ("Plots", "false")):
            require(any(c["label"] == tr(group) and c["expanded"] == expanded
                        for c in state["controls"]), f"Unexpected layout for {group} at {stage}")
        checked = {c["label"] for c in state["controls"] if c["checked"]}
        missing = [tr(option) for option in cell_controls if tr(option) not in checked]
        require(not missing, f"Cell controls not checked at {stage}: {missing}")
        if complete:
            extra_titles = (["Association Indices", "Prediction Error Indices"] if nominal
                            else ["Paired Comparisons Description", "Association Indices"])
            require([entry["caption"] for entry in state["tables"] if entry["id"] != FREQ] ==
                    [tr(title) for title in extra_titles], "Localized result captions")
            if nominal:
                note = tr("Empty defined categories are retained in frequencies and "
                          "excluded from association calculations.")
                require(all(note in " ".join(cell for line in entry["footer"] for cell in line)
                            for entry in state["tables"] if entry["id"] != FREQ),
                        "Localized note on unused categories")
            check_table(table(state), row_levels, col_levels, (row, col), observations, metrics, tr)
            if ordinal_association:
                counts, indices = association_reference(observations, row_levels, col_levels)
                check_association(state, row, col, counts, indices, tr)
        capture(stage, context, state, target_state(gui))
        return state["tables"]

    if acceptance:
        transfer(gui, row_var, 0)
        transfer(gui, col_var, 1)
        complete = capture_step("both", row_var, col_var)
        if ordinal_association:
            expand("Plots", True)
            check_plots(gui, tr, capture, complete, together=True, result_labels=result_labels)
            expand("Plots", False)
        transfer(gui, col_var, 1, remove=True)
        if ordinal_association:
            transfer(gui, "OrdConstant", 1)
            capture_step("constant", row_var, "OrdConstant")
            transfer(gui, "OrdConstant", 1, remove=True)
        else:
            capture_step("removed", row=row_var)
        transfer(gui, col_var, 1)
        require(complete == capture_step("restored", row_var, col_var),
                "Restored result tables and notes match the original")
        return

    capture_step("none")
    transfer(gui, row_var, 0)
    capture_step("row-only", row=row_var)
    transfer(gui, row_var, 0, remove=True)
    transfer(gui, col_var, 1)
    capture_step("column-only", col=col_var)
    transfer(gui, row_var, 0)
    complete = capture_step("both", row_var, col_var)
    transfer(gui, col_var, 1, remove=True)
    transfer(gui, row_var, 0, remove=True)
    transfer(gui, col_var, 0)
    transfer(gui, row_var, 1)
    capture_step("swapped", col_var, row_var)
    transfer(gui, row_var, 1, remove=True)
    capture_step("removed", row=col_var)
    transfer(gui, col_var, 0, remove=True)
    transfer(gui, row_var, 0)
    transfer(gui, col_var, 1)
    restored = capture_step("restored", row_var, col_var)
    require(complete == restored, "Restored result tables match original orientation")

    if ordinal_association:
        transfer(gui, col_var, 1, remove=True)
        transfer(gui, "OrdConstant", 1)
        capture_step("constant", row_var, "OrdConstant")
        transfer(gui, "OrdConstant", 1, remove=True)
        transfer(gui, col_var, 1)
        recovered = capture_step("recovered", row_var, col_var)
        require(complete == recovered, "Recovered tables and notes match the original result")
        expand("Plots", True)
        check_plots(gui, tr, capture, complete, result_labels=result_labels)


def check_plots(gui, tr, capture, expected_tables, *, together=False, result_labels=None):
    titles = {plot: tr((result_labels or {}).get(plot, label)) for plot, label in PLOTS.items()}
    context = until(gui.results_context, "Plot results frame")
    if together:
        previous = {plot: plot_source(gui, context, plot) for plot in PLOTS}
        for label in PLOTS.values():
            set_control(gui, "label", tr(label), '.querySelector("input").checked', True)
        row_images = {}
        for axis, axis_label in (("xrows", "Rows"), ("xcols", "Columns")):
            set_control(gui, f"label:has(#{axis})", tr(axis_label),
                        '.querySelector("input").checked', True)
            context, state = gui.settle(lambda s: s["tables"] == expected_tables and
                                        all(title in s["titles"] for title in titles.values()))
            for plot, label in PLOTS.items():
                asset, png = capture_plot(gui, context, plot, previous[plot], titles[plot])
                previous[plot] = asset["source"]
                if axis == "xrows":
                    row_images[plot] = png
                else:
                    require(row_images[plot] != png, f"{label} changed after switching orientation")
                capture(f"{plot}-{axis}", context, state, target_state(gui),
                        plot=(plot, asset, png))
        return

    for plot, label in PLOTS.items():
        previous = plot_source(gui, context, plot)
        set_control(gui, "label", tr(label), '.querySelector("input").checked', True)
        first = None
        for axis in ("xrows", "xcols"):
            set_control(gui, f"label:has(#{axis})", tr("Rows" if axis == "xrows" else "Columns"),
                        '.querySelector("input").checked', True)
            context, state = gui.settle(lambda s: s["tables"] == expected_tables and
                                        titles[plot] in s["titles"])
            asset, png = capture_plot(gui, context, plot, previous, titles[plot])
            previous = asset["source"]
            if axis == "xrows":
                first = png
            else:
                require(first != png, f"{label} changed after switching orientation")
            capture(f"{plot}-{axis}", context, state, target_state(gui),
                    plot=(plot, asset, png))
        set_control(gui, "label", tr(label), '.querySelector("input").checked', False)
        gui.settle(lambda s: s["tables"] == expected_tables and titles[plot] not in s["titles"])
