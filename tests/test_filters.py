import io
import unittest
from unittest.mock import patch

import utunes


class ReadFilterTests(unittest.TestCase):
    def test_malformed_filter_reports_the_offending_argument(self):
        for invalid in ("album:example", "=missing", "album=["):
            for previous in ([], ["-f", "artist=example"]):
                argv = ["utunes", "read", "", *previous, "-f", invalid]
                with self.subTest(argv=argv), patch("sys.argv", argv), patch(
                    "sys.stderr", new_callable=io.StringIO
                ) as stderr:
                    with self.assertRaises(SystemExit) as exit_code:
                        utunes.main()
                    self.assertEqual(exit_code.exception.code, 2)
                    self.assertIn(repr(invalid), stderr.getvalue())

    def test_filter_preserves_equals_in_regex(self):
        argv = ["utunes", "read", "", "-f", "album=a=b"]
        with patch("sys.argv", argv), patch("utunes.subcmd_read") as read:
            with self.assertRaises(SystemExit) as exit_code:
                utunes.main()
        self.assertEqual(exit_code.exception.code, 0)
        self.assertEqual(read.call_args.kwargs["filters"], [("album", "a=b")])
