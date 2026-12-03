"""Synthetic fixture and scenario-specific expectations."""

from collections import Counter
import csv
from decimal import Decimal, ROUND_HALF_UP
import statistics

VALUES = [value for value in range(1, 41) for _ in range(1 + value % 3)] + [40]
ROWS = ("A", "B", "UnusedRow")
COLUMNS = ("X", "Y", "UnusedColumn")
PAIRS = (("A", "X"), ("A", "X"), ("A", "Y"), ("B", "X"),
         ("B", "Y"), ("B", "Y"), ("B", "Y"), ("", "X"))
LOCALES = {
    "en": ("Statistics", "Frequencies of NumericLow", "Frequency tables", "Note.",
           ("N", "Mean", "Standard deviation", "Min", "Max")),
    "es": ("Estadísticos", "Frecuencias de NumericLow", "Tablas de frecuencias", "Nota.",
           ("N", "Media", "Desviación típica", "Mín.", "Máx.")),
    "ca": ("Estadístics", "Freqüències de NumericLow", "Taules de freqüències", "Nota.",
           ("N", "Mitjana", "Desviació típica", "Mín.", "Màx.")),
}


def numeric_fixture(path):
    with path.open("w", newline="", encoding="utf-8") as file:
        writer = csv.writer(file)
        writer.writerow(("NumericLow", "SyntheticID"))
        for index, value in enumerate([*VALUES, "", ""], 1):
            writer.writerow((value, index))


def require(condition, description):
    if not condition:
        raise AssertionError(description)


def percent(count, total):
    return str((Decimal(100 * count) / total).quantize(
        Decimal("0.1"), rounding=ROUND_HALF_UP)) + "%"


def numerical(gui, locale, capture):
    title, frequency_title, frequency_option, note, labels = LOCALES[locale]
    gui.open("numSummary")

    def empty(state):
        tables = state["tables"]
        return len(tables) == 1 and tables[0]["header"] == [[""]] and bool(tables[0]["rows"])

    def full(state):
        tables = state["tables"]
        return (len(tables) == 2 and len(tables[0]["rows"]) == 41 and
                tables[1]["header"] == [["", "NumericLow"]] and
                len(tables[1]["rows"]) == len(labels) and all(
                    len(row) == 2 and row[1] for row in tables[1]["rows"]))

    def check_empty(state):
        require(state["tables"][0]["caption"] == title, "Localized initial title")
        require(all(len(row) == 1 for row in state["tables"][0]["rows"]),
                "No values remain without a selection")

    context, initial = gui.settle(empty)
    check_empty(initial)
    # Expand this group so that the control evidence covers the active statistics.
    gui.option_text("button[aria-level]", title)
    context, initial = gui.settle(empty)
    capture("initial", context, initial)
    gui.variable("NumericLow")
    context, selected = gui.settle(full)
    frequency, summary = selected["tables"]
    require(frequency["caption"] == frequency_title and summary["caption"] == title,
            "Localized result captions and unchanged variable name")
    require(tuple(row[0] for row in summary["rows"]) == labels, "Localized statistic labels")
    require(frequency["footer"][0][0].startswith(note), "Localized frequency note")
    require(any(control["label"] == frequency_option and control["checked"]
                for control in selected["controls"]), "Localized frequency control")

    total = len(VALUES)
    cumulative = 0
    for row, (value, count) in zip(frequency["rows"][:-1],
                                   sorted(Counter(VALUES).items()), strict=True):
        cumulative += count
        rendered = ["".join(cell.split()) for cell in row]
        require(rendered == [str(value), str(count), str(cumulative),
                             percent(count, total), percent(cumulative, total)],
                f"Frequency row {value}: {rendered}, cumulative {cumulative} of {total}")
    require(frequency["rows"][-1][1] == "2", "Missing count")
    require([row[1] for row in summary["rows"]] == [
        str(total), f"{statistics.mean(VALUES):.3g}", f"{statistics.stdev(VALUES):.3g}",
        str(min(VALUES)), str(max(VALUES))], "Numerical summary values")
    capture("selected", context, selected)

    gui.variable("NumericLow", remove=True)
    context, removed = gui.settle(empty)
    check_empty(removed)
    capture("removed", context, removed)
    gui.variable("NumericLow")
    context, restored = gui.settle(full)
    require(selected["tables"] == restored["tables"], "Restored tables match exactly")
    capture("restored", context, restored)


def contingency_cases():
    """Contracts for directed GUI scenarios with declared factor metadata.

    Seed unused levels in an OMV fixture before running these cases in jamovi.
    CSV inference alone cannot express unused levels or ordinal order.
    """
    for analysis in ("bivcat", "bivord"):
        yield {
            "analysis": analysis, "rows": ROWS, "columns": COLUMNS, "input": PAIRS,
            "measurement": "nominal" if analysis == "bivcat" else "ordinal",
            "steps": ["none", "row-only", "column-only", "both", "swap", "remove"],
            "options": ["obs", "pcRow", "pcCol", "pcTot"] +
                       (["exp"] if analysis == "bivcat" else []),
            "checks": ["incomplete selection placeholders", "declared order and unused levels",
                       "observed counts", "row, column and total percentages",
                       "marginal and grand totals", "clear previous table on removal"],
            "status": "prepared; typed fixture and desktop interaction pending",
        }


def contingency_reference(pairs, rows, columns):
    counts = Counter((row, column) for row, column in pairs
                     if row in rows and column in columns)
    row_totals = {row: sum(counts[row, column] for column in columns) for row in rows}
    col_totals = {col: sum(counts[row, col] for row in rows) for col in columns}
    total = sum(row_totals.values())

    def ratio(value, denominator):
        return value / denominator if denominator else None

    return {
        "row_totals": row_totals, "column_totals": col_totals, "total": total,
        "cells": [
            {"row": row, "column": col, "observed": counts[row, col],
             "expected": ratio(row_totals[row] * col_totals[col], total),
             "row_proportion": ratio(counts[row, col], row_totals[row]),
             "column_proportion": ratio(counts[row, col], col_totals[col]),
             "total_proportion": ratio(counts[row, col], total)}
            for row in rows for col in columns
        ],
    }
