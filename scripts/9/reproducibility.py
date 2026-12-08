"""Compare the two phase 9A artifacts while retaining their original hashes."""

from datetime import datetime
import hashlib
from pathlib import Path
import re
from zipfile import ZipFile

PACKAGE = "R/saRa/"
TEXT_FIELDS = {
    PACKAGE + "DESCRIPTION": (
        rb"^(Built: R [^;\r\n]+; [^;\r\n]*; )(\d{4}-\d\d-\d\d \d\d:\d\d:\d\d UTC)(; [^;\r\n]+)$",
        "%Y-%m-%d %H:%M:%S UTC",
    ),
    **dict.fromkeys(("jamovi.yaml", "jamovi-full.yaml"), (
        rb"^(build-time: ')(\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d\.\d{3}Z)(')$",
        "%Y-%m-%dT%H:%M:%S.%fZ",
    )),
}
R_FILES = {PACKAGE + name for name in ("Meta/package.rds", "R/saRa.rdb", "R/saRa.rdx")}


def temporal_field(data, name):
    pattern, date_format = TEXT_FIELDS[name]
    matches = list(re.finditer(pattern, data, re.MULTILINE))
    if len(matches) != 1:
        raise ValueError(f"{name}: expected one timestamp in the native format")
    start, end = matches[0].span(2)
    stamp = data[start:end].decode("ascii")
    datetime.strptime(stamp, date_format)
    return data[:start] + data[end:], stamp


def inventory(archive):
    names = archive.namelist()
    if len(set(names)) != len(names):
        raise ValueError("Duplicate ZIP members")
    files = {}
    for entry in archive.infolist():
        parts = entry.filename.rstrip("/").split("/")
        if parts[0] != "saRa" or any(p in ("", ".", "..") or "\\" in p for p in parts):
            raise ValueError(f"Unexpected ZIP member: {entry.filename}")
        if not entry.is_dir():
            files["/".join(parts[1:])] = hashlib.sha256(archive.read(entry)).hexdigest()
    return files


def compare(first, second, work, record, compare_r):
    """Populate the evidence record even if equivalence fails."""
    record["archive_hashes"] = []
    for path in (first, second):
        digest = hashlib.sha256()
        with path.open("rb") as stream:
            for block in iter(lambda: stream.read(1024 * 1024), b""):
                digest.update(block)
        record["archive_hashes"].append(digest.hexdigest())
    record["binary"] = "PASS" if len(set(record["archive_hashes"])) == 1 else "FAIL"
    with ZipFile(first) as left, ZipFile(second) as right:
        a, b = inventory(left), inventory(right)
        changed = sorted(name for name in a.keys() & b.keys() if a[name] != b[name])
        record.update(
            identical_files=len(a.keys() & b.keys()) - len(changed),
            payload_identical=a == b,
            added={name: b[name] for name in sorted(b.keys() - a.keys())},
            removed={name: a[name] for name in sorted(a.keys() - b.keys())},
            changed={name: [a[name], b[name]] for name in changed},
        )
        if a.keys() != b.keys():
            raise ValueError("Extracted file inventories differ")
        unexpected = set(changed) - TEXT_FIELDS.keys() - R_FILES
        if unexpected:
            raise ValueError(f"Unexpected file changes: {', '.join(sorted(unexpected))}")
        record["timestamps"] = {}
        for name in TEXT_FIELDS:
            if name in changed:
                x, date_x = temporal_field(left.read("saRa/" + name), name)
                y, date_y = temporal_field(right.read("saRa/" + name), name)
                record["timestamps"][name] = [date_x, date_y]
                if x != y:
                    raise ValueError(f"{name}: changes outside the timestamp")
        if changed and (R_FILES | {PACKAGE + "DESCRIPTION"}).intersection(changed):
            roots = (work / "first", work / "second")
            for archive, root in zip((left, right), roots):
                for name in R_FILES | {PACKAGE + "DESCRIPTION"}:
                    destination = root / Path(name).relative_to(PACKAGE)
                    destination.parent.mkdir(parents=True, exist_ok=True)
                    destination.write_bytes(archive.read("saRa/" + name))
            compare_r(*roots)
