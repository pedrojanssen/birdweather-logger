#!/usr/bin/env python3
"""Archive missing complete Costa Rica days, one small CSV per day."""
from __future__ import annotations

import argparse
import os
from datetime import date, datetime, timedelta
from pathlib import Path
from zoneinfo import ZoneInfo

from fetch_live_detections import DEFAULT_TIMEZONE, fetch_day, write_csv

# The existing master is frozen through this date, not rewritten.
FIRST_NEW_DAY = date(2026, 11, 9)


def missing_days(data_dir: Path, today: date, first: date = FIRST_NEW_DAY):
    day = first
    while day < today:
        path = data_dir / day.isoformat() / "detections.csv"
        if not path.is_file() or path.stat().st_size == 0:
            yield day
        day += timedelta(days=1)


def archive(data_dir: Path, station_token: str, today: date, first: date = FIRST_NEW_DAY):
    failures = []
    for day in missing_days(data_dir, today, first):
        path = data_dir / day.isoformat() / "detections.csv"
        temp = path.with_suffix(".tmp")
        try:
            rows = fetch_day(station_token, day)
            write_csv(rows, temp)
            temp.replace(path)
            print(f"{day}: archived {len(rows)} detections", flush=True)
        except (RuntimeError, OSError) as error:
            temp.unlink(missing_ok=True)
            print(f"{day}: archive failed ({type(error).__name__})", flush=True)
            failures.append(day)
    return failures


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-dir", type=Path, default=Path("data"))
    parser.add_argument("--from-date", type=date.fromisoformat, default=FIRST_NEW_DAY)
    args = parser.parse_args()
    token = os.environ.get("BW_DEVICE_ID", "").strip()
    if not token:
        raise SystemExit("Missing BW_DEVICE_ID environment variable")
    today = datetime.now(ZoneInfo(DEFAULT_TIMEZONE)).date()
    failures = archive(args.data_dir, token, today, args.from_date)
    if failures:
        raise SystemExit(f"{len(failures)} days failed; successful days can still be published")


if __name__ == "__main__":
    main()
