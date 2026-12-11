#!/usr/bin/env python3
"""Build a temporary deduplicated CSV from frozen history and daily archives."""
from __future__ import annotations

import argparse
import csv
from pathlib import Path

from archive_detections import FIRST_NEW_DAY


def archive_paths(data_dir: Path):
    frozen = data_dir / "master_detections.csv"
    if not frozen.is_file():
        raise FileNotFoundError(frozen)
    yield frozen
    for path in sorted(data_dir.glob("????-??-??/detections.csv")):
        if path.parent.name >= FIRST_NEW_DAY.isoformat():
            yield path


def merge(data_dir: Path, output: Path):
    paths = list(archive_paths(data_dir))
    if any(output.resolve() == path.resolve() for path in paths):
        raise ValueError("Output must not overwrite an archive input")
    fields = []
    for path in paths:
        with path.open(encoding="utf-8-sig", newline="") as handle:
            header = csv.DictReader(handle).fieldnames or []
            if not {"timestamp", "species.commonName"}.issubset(header):
                raise ValueError(f"Invalid detection CSV header: {path}")
            fields.extend(name for name in header if name not in fields)
    output.parent.mkdir(parents=True, exist_ok=True)
    temporary = output.with_suffix(output.suffix + ".tmp")
    seen = set()
    count = 0
    try:
        with temporary.open("w", encoding="utf-8", newline="") as handle:
            writer = csv.DictWriter(handle, fieldnames=fields)
            writer.writeheader()
            for path in paths:
                with path.open(encoding="utf-8-sig", newline="") as source:
                    for row in csv.DictReader(source):
                        if None in row:
                            raise ValueError(f"Malformed detection CSV row: {path}")
                        identifier = next((str(row.get(key) or "").strip()
                            for key in ("id", "detectionId", "detection_id")
                            if str(row.get(key) or "").strip() not in ("", "NA")), "")
                        if identifier and identifier in seen:
                            continue
                        if identifier:
                            seen.add(identifier)
                        writer.writerow(row)
                        count += 1
        temporary.replace(output)
    finally:
        temporary.unlink(missing_ok=True)
    print(f"Combined {count} detections from {len(paths)} archive files")
    return count


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-dir", type=Path, default=Path("data"))
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    merge(args.data_dir, args.output)
