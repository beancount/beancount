__copyright__ = "Copyright (C) 2018-2019, 2024-2025  Martin Blais"
__license__ = "GNU GPLv2"

import textwrap
import unittest

from beancount import loader


class TestMatchAverageCost(unittest.TestCase):
    def test_match_average_cost(self):
        setup = """
          plugin "beancount.plugins.check_average_cost"
          plugin "beancount.plugins.auto_accounts"

          2018-01-01 open Assets:US:Cash
          2018-01-01 open Assets:US:Retirement         "NONE"
          2018-01-01 open Income:US:Retirement:Pnl

          2018-05-01 * "Buy"
            Assets:US:Retirement            100 MSFT {56.00 USD}
            Assets:US:Retirement            100 MSFT {60.00 USD}
            Assets:US:Cash               -11600 USD
        """
        for string in [
            """
          2018-09-01 * "Precisely equal."
            Assets:US:Retirement            -50 MSFT {58.00 USD} @ 61.00 USD
            Assets:US:Cash              3050.00 USD
            Income:US:Retirement:Pnl
        """,
            """
          2018-09-02 * "Above but within range."
            Assets:US:Retirement            -50 MSFT {58.00 * 1.01 USD} @ 61.00 USD
            Assets:US:Cash              3050.00 USD
            Income:US:Retirement:Pnl
        """,
            """
          2018-09-03 * "Below but within range."
            Assets:US:Retirement            -50 MSFT {58.00 * 0.99 USD} @ 61.00 USD
            Assets:US:Cash              3050.00 USD
            Income:US:Retirement:Pnl
        """,
        ]:
            entries, errors, _ = loader.load_string(textwrap.dedent(setup + string))
            self.assertEqual([], errors)

        for string in [
            """
          2018-09-04 * "Above and out of range."
            Assets:US:Retirement            -50 MSFT {58.00 * 1.02 USD} @ 61.00 USD
            Assets:US:Cash              3050.00 USD
            Income:US:Retirement:Pnl
        """,
            """
          2018-09-05 * "Below and out of range."
            Assets:US:Retirement            -50 MSFT {58.00 * 0.98 USD} @ 61.00 USD
            Assets:US:Cash              3050.00 USD
            Income:US:Retirement:Pnl
        """,
        ]:
            entries, errors, _ = loader.load_string(textwrap.dedent(setup + string))
            self.assertEqual(1, len(errors))

    def test_configured_tolerance_boundaries(self):
        ledger = """
          plugin "beancount.plugins.check_average_cost" "0.0001"

          2018-01-01 open Assets:Brokerage "NONE"
          2018-01-01 open Assets:Cash

          2018-05-01 * "Buy"
            Assets:Brokerage   2 MSFT {100 USD}
            Assets:Cash

          2018-05-02 * "Reduce"
            Assets:Brokerage  -1 MSFT {COST USD}
            Assets:Cash
        """
        # One basis point on 100 USD permits exactly one cent either way.
        for cost in ("99.99", "100.01", "99.98", "100.02"):
            with self.subTest(cost=cost):
                _, errors, _ = loader.load_string(
                    textwrap.dedent(ledger.replace("COST", cost))
                )
                if cost in ("99.99", "100.01"):
                    self.assertEqual([], errors)
                else:
                    self.assertEqual(1, len(errors))
                    self.assertIn("Cost basis on reducing posting", errors[0].message)

    def test_reducing_posting_without_cost(self):
        # A "NONE" booking account may also hold cash; reducing it (no cost)
        # must not crash the plugin.
        entries, errors, _ = loader.load_string(
            textwrap.dedent("""
          plugin "beancount.plugins.check_average_cost"

          2018-01-01 open Assets:US:Brokerage          "NONE"
          2018-01-01 open Equity:Opening-Balances

          2018-05-01 * "Deposit"
            Assets:US:Brokerage         1000.00 USD
            Equity:Opening-Balances

          2018-05-02 * "Withdraw"
            Assets:US:Brokerage         -100.00 USD
            Equity:Opening-Balances
        """)
        )
        self.assertEqual([], errors)


if __name__ == "__main__":
    unittest.main()
