import csv
import sys
import tempfile
import unittest
from datetime import date
from pathlib import Path
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
from archive_detections import archive, missing_days
from merge_detection_archive import merge
from fetch_live_detections import fetch_day


class ArchiveTest(unittest.TestCase):
    def test_merge_keeps_history_and_new_columns_without_duplicates(self):
        with tempfile.TemporaryDirectory() as root:
            data = Path(root) / "data"
            data.mkdir()
            frozen = data / "master_detections.csv"
            original = "id,timestamp,species.commonName\n1,2026-11-08T12:00:00Z,A\n"
            frozen.write_text(original)
            daily = data / "2026-11-09" / "detections.csv"
            daily.parent.mkdir()
            daily.write_text("id,timestamp,species.commonName,confidence\n1,2026-11-08T12:00:00Z,A,.8\n2,2026-11-09T12:00:00Z,B,.9\n")
            output = Path(root) / "combined.csv"
            self.assertEqual(merge(data, output), 2)
            with output.open() as handle:
                rows = list(csv.DictReader(handle))
            self.assertEqual([row["id"] for row in rows], ["1", "2"])
            self.assertEqual(rows[1]["confidence"], ".9")
            self.assertEqual(frozen.read_text(), original)
            with self.assertRaises(ValueError):
                merge(data, frozen)

    def test_missing_and_failed_days_are_retried(self):
        with tempfile.TemporaryDirectory() as root:
            data = Path(root)
            today = date(2026, 11, 11)
            with patch("archive_detections.fetch_day", side_effect=[RuntimeError(), []]):
                self.assertEqual(archive(data, "token", today), [date(2026, 11, 9)])
            self.assertEqual(list(missing_days(data, today)), [date(2026, 11, 9)])
            self.assertTrue((data / "2026-11-10" / "detections.csv").is_file())

    def test_archive_day_uses_local_dates_and_no_avian_filter(self):
        response = {"detections": [
            {"id": 1, "timestamp": "2026-11-09T05:59:59Z"},
            {"id": 2, "timestamp": "2026-11-09T06:00:00Z"},
        ]}
        with patch("fetch_live_detections.request_page", return_value=response) as request:
            self.assertEqual([r["id"] for r in fetch_day("token", date(2026, 11, 9))], [2])
            self.assertNotIn("classification", request.call_args.args[0])


if __name__ == "__main__":
    unittest.main()
