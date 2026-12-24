__copyright__ = "Copyright (C) 2014, 2016-2017, 2019, 2021, 2024-2025  Martin Blais"
__license__ = "GNU GPLv2"

import unittest
from pathlib import Path
from unittest import mock

import click.testing

from beancount import loader
from beancount.ops import validation
from beancount.scripts import check
from beancount.utils import test_utils


class TestScriptCheck(test_utils.ClickTestCase):
    def test_auto_cache_mode(self):
        """Switching modes must recheck undeclared accounts, even on a warm cache."""
        with test_utils.tempdir() as tmp:
            ledger = Path(tmp, "ledger.bean")
            ledger.write_text(
                '2025-01-01 * "interest"\n  Income:Interest -1 USD\n  Assets:Cash 1 USD\n'
            )
            args = ["--cache-filename", str(Path(tmp, "cache")), str(ledger)]
            runner = click.testing.CliRunner()
            with (
                mock.patch.object(loader, "PICKLE_CACHE_THRESHOLD", 0),
                mock.patch.object(loader, "_load_file"),
                mock.patch.object(validation, "VALIDATIONS", validation.VALIDATIONS.copy()),
                mock.patch.object(
                    loader, "_uncached_load_file", wraps=loader._uncached_load_file
                ) as parse,
            ):
                for flags, expected_calls in (
                    (["--auto"], 1),
                    ([], 2),
                    ([], 2),
                    (["--auto"], 3),
                    (["--auto"], 3),
                ):
                    result = runner.invoke(check.main, [*flags, *args])
                    self.assertEqual(result.exit_code, 0 if flags else 1, result.output)
                    if flags:
                        self.assertEqual("", result.output)
                    else:
                        self.assertIn("unknown account 'Income:Interest'", result.output)
                        self.assertIn("unknown account 'Assets:Cash'", result.output)
                    self.assertEqual(expected_calls, parse.call_count)

    @test_utils.docfile
    def test_success(self, filename):
        """
        2013-01-01 open Expenses:Restaurant
        2013-01-01 open Assets:Cash

        2014-03-02 * "Something"
          Expenses:Restaurant   50.02 USD
          Assets:Cash
        """
        result = self.run_with_args(check.main, filename)
        self.assertLines("", result.stdout)

    @test_utils.docfile
    def test_fail(self, filename):
        """
        2013-01-01 open Expenses:Restaurant
        2013-01-01 open Assets:Cash

        2014-03-02 * "Something"
          Expenses:Restaurant   50.02 USD
          Assets:Cash

        2014-03-07 balance Assets:Cash  100 USD
        """
        # We should use mix_stderr=False and we check for the error
        # message on result.stderr, but it does not work. See
        # https://github.com/pallets/click/issues/1761
        runner = click.testing.CliRunner()
        result = runner.invoke(check.main, [filename])
        self.assertEqual(result.exit_code, 1)
        self.assertRegex(result.output, "Balance failed")
        self.assertRegex(result.output, "Assets:Cash")

    @test_utils.docfile
    def test_auto_plugins(self, filename):
        """
        2014-03-02 * "Something"
          Expenses:Restaurant   50.02 USD
          Assets:Cash
        """
        # We should use mix_stderr=False and we check for the error
        # message on result.stderr, but it does not work. See
        # https://github.com/pallets/click/issues/1761
        runner = click.testing.CliRunner()
        result = runner.invoke(check.main, ["--auto", filename])
        self.assertEqual(result.exit_code, 0)
        self.assertEqual("", result.output.strip())


if __name__ == "__main__":
    unittest.main()
