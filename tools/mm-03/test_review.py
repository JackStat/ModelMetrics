"""Exercise the reviewer on temporary copies of the checked-in observations."""
import contextlib
import io
from pathlib import Path
import shutil
import tempfile
import unittest

from review import read, review


class EvidenceTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        source = Path(__file__).resolve().parent / "evidence"
        self.base = Path(tmp.name) / "copy"
        shutil.copytree(source, self.base)
        self.summary = self.base / "summary.tsv"

    def change_first(self, file, column, value):
        path = self.base / file
        rows = path.read_text().splitlines()
        row = rows[1].split("\t")
        row[rows[0].split("\t").index(column)] = value
        rows[1] = "\t".join(row)
        path.write_text("\n".join(rows) + "\n")

    def check_results(self):
        with contextlib.redirect_stdout(io.StringIO()):
            review(self.base)

    def test_rebuild(self):
        saved = self.summary.read_bytes()
        self.check_results()
        self.assertEqual(self.summary.read_bytes(), saved)
        self.assertEqual(len(read(self.summary)), 48)

    def test_issue29_quarantines_entire_setting(self):
        self.change_first("cran-repeat.tsv", "auc", "-0.4")
        with self.assertRaisesRegex(ValueError, "issue 29"):
            self.check_results()
        rows = read(self.summary)
        self.assertEqual(len(rows), 36)
        self.assertFalse(any(r["build"] == "cran" and r["mode"] == "default" for r in rows))

    def test_failed_warmup_omits_the_pair(self):
        self.change_first("github-trials.tsv", "aucs", "NaN")
        with self.assertRaisesRegex(ValueError, "unstable or incorrect"):
            self.check_results()
        self.assertEqual(len(read(self.summary)), 47)

    def test_profile_must_match_timed_result(self):
        self.change_first("memory.tsv", "auc", "0.5,0.5,0.5")
        with self.assertRaisesRegex(ValueError, "unstable or incorrect"):
            self.check_results()
        self.assertEqual(len(read(self.summary)), 47)

    def test_changed_scores_fail_closed(self):
        self.change_first("github-inputs.tsv", "sha256", "different")
        with self.assertRaisesRegex(ValueError, "Different inputs"):
            self.check_results()
        self.assertFalse(self.summary.exists())

    def test_missing_batch_leaves_no_stale_claim(self):
        path = self.base / "cran-trials.tsv"
        path.write_text("\n".join(path.read_text().splitlines()[:-1]) + "\n")
        with self.assertRaisesRegex(ValueError, "pair missing"):
            self.check_results()
        self.assertFalse(self.summary.exists())


if __name__ == "__main__":
    unittest.main()
