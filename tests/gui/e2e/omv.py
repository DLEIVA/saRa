"""Small deterministic OMV 11 data-only fixture for GUI-2."""

import json
import struct
from zipfile import ZipFile, ZipInfo

from scenarios import COLUMNS, PAIRS, ROWS


def columns(constant=False):
    for measure, prefix in (("Nominal", "Nom"), ("Ordinal", "Ord")):
        yield prefix + "Rows", measure, ROWS
        yield prefix + "Cols", measure, COLUMNS
    if constant:
        yield "OrdConstant", "Ordinal", ("Constant",)


def make_fixture(path, locale, constant=False):
    fields = []
    levels = {}
    data = bytearray()
    for index, (name, measure, labels) in enumerate(columns(constant)):
        fields.append({"name": name, "id": index + 1, "columnType": "Data",
                       "dataType": "Integer", "measureType": measure, "type": "integer",
                       "trimLevels": False})
        codes = {label: n + 1 for n, label in enumerate(labels)}
        levels[name] = {"labels": [[code, label, str(code), True, False, False] for label, code in codes.items()]}
        data.extend(struct.pack(f"<{len(PAIRS)}i",
                                *(codes.get(pair[index % 2], -2147483648) if name != "OrdConstant"
                                  else 1 for pair in PAIRS)))
    with ZipFile(path, "w") as archive:
        archive.writestr(ZipInfo("meta"), "Manifest-Version: 1.0\nData-Archive-Version: 1.0.2\n"
                         "jamovi-Archive-Version: 11.0\nCreated-By: saRa GUI-2 fixture\n")
        archive.writestr(ZipInfo("metadata.json"), json.dumps({
            "document": {"resultsLanguage": locale},
            "dataSet": {"rowCount": len(PAIRS), "columnCount": len(fields), "fields": fields}
        }, ensure_ascii=False))
        archive.writestr(ZipInfo("xdata.json"), json.dumps(levels, ensure_ascii=False))
        archive.writestr(ZipInfo("data.bin"), data)


def read_fixture(path):
    """Read only the data and declared metadata, independent of saved analyses."""
    with ZipFile(path) as archive:
        metadata = json.loads(archive.read("metadata.json"))
        dataset = metadata["dataSet"]
        labels = json.loads(archive.read("xdata.json"))
        fields = []
        for field in dataset["fields"]:
            name = field["name"]
            fields.append({"name": name, "measure": field["measureType"],
                           "type": field["dataType"], "trim_levels": (
                               None if field["measureType"] == "Continuous"
                               else field.get("trimLevels", True)),
                           "levels": (
                               labels.get(name, {}).get("labels", [])
                               if field["measureType"] == "Continuous"
                               else labels[name]["labels"])})
        values = list(struct.iter_unpack("<i", archive.read("data.bin")))
    return {"fields": fields, "rows": dataset["rowCount"], "values": [v[0] for v in values],
            "locale": metadata["document"]["resultsLanguage"]}
