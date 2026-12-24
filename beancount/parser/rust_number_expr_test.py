import textwrap
import unittest
from decimal import Decimal

from beancount.parser import parser as parser_mod


class TestRustNumberExpr(unittest.TestCase):
    def parse(self, src: str):
        return parser_mod.parse_string(textwrap.dedent(src))

    def test_amount_allows_unary_minus_parentheses(self):
        entries, errors, _ = self.parse(
            """
            2014-01-01 * \"Expr\"
              Assets:Cash  -(1-2) CNY
              Equity:Opening-Balances
            """
        )

        self.assertFalse(errors)
        self.assertEqual(1, len(entries))

        txn = entries[0]
        self.assertEqual(2, len(txn.postings))

        units = txn.postings[0].units
        self.assertEqual("CNY", units.currency)
        self.assertEqual(Decimal("1"), units.number)

    def test_valid_thousands_grouping(self):
        entries, errors, _ = self.parse(
            """
            2000-01-01 balance Assets:Something 12,345 USD
            """
        )

        self.assertFalse(errors)
        self.assertEqual(1, len(entries))
        self.assertEqual(Decimal("12345"), entries[0].amount.number)

    def test_invalid_thousands_grouping_reports_error_and_recovers(self):
        for expression in (
            "1,,000",
            "1234,567",
            ",000",
            "1.0,0",
            "1,23,45,67,890.00",
            "10,",
        ):
            with self.subTest(expression=expression):
                entries, errors, _ = self.parse(
                    f"""
                    2000-01-01 open Assets:Before
                    2000-01-02 balance Assets:Something {expression} USD
                    2000-01-03 open Assets:After
                    """
                )

                self.assertEqual(1, len(errors))
                self.assertIn("Invalid number format", errors[0].message)
                self.assertEqual(
                    ["Assets:Before", "Assets:After"], [entry.account for entry in entries]
                )

    def test_division_errors_report_and_recover(self):
        for expression, exception_name in (
            ("1 / 0", "DivisionByZero"),
            ("0 / 0", "InvalidOperation"),
        ):
            with self.subTest(expression=expression):
                entries, errors, _ = self.parse(
                    f"""
                    2000-01-01 open Assets:Before
                    2000-01-02 balance Assets:Something {expression} USD
                    2000-01-03 open Assets:After
                    """
                )

                self.assertEqual(1, len(errors))
                self.assertIn(exception_name, errors[0].message)
                self.assertEqual(3, errors[0].source["lineno"])
                self.assertEqual(
                    ["Assets:Before", "Assets:After"], [entry.account for entry in entries]
                )

    def test_number_expr_error_drops_transaction_only(self):
        entries, errors, _ = self.parse(
            """
            2000-01-01 open Assets:Before
            2000-01-02 * "Test"
              Assets:Something 2 USD
              Assets:Something 1 / 0 USD
              Assets:Something 3 USD
            2000-01-03 open Assets:After
            """
        )

        self.assertEqual(1, len(errors))
        self.assertIn("DivisionByZero", errors[0].message)
        self.assertEqual(5, errors[0].source["lineno"])
        self.assertEqual(
            ["Assets:Before", "Assets:After"], [entry.account for entry in entries]
        )

    def test_error_message_includes_exception_and_location(self):
        _, errors, _ = parser_mod.parse_string(
            "2000-01-01 balance Assets:Something 1 / 0 USD",
            report_filename="arithmetic.beancount",
            report_firstline=42,
        )
        self.assertEqual(1, len(errors))
        self.assertEqual("arithmetic.beancount", errors[0].source["filename"])
        self.assertEqual(42, errors[0].source["lineno"])
        self.assertIn("decimal.DivisionByZero", errors[0].message)
        self.assertIn("(arithmetic.beancount:42)", errors[0].message)

    def test_invalid_number_message_includes_value_error_and_location(self):
        _, errors, _ = parser_mod.parse_string(
            "2000-01-01 balance Assets:Something 1,,000 USD",
            report_filename="bad-number.beancount",
            report_firstline=7,
        )
        self.assertEqual(1, len(errors))
        self.assertEqual(7, errors[0].source["lineno"])
        self.assertIn("ValueError: Invalid number format: '1,,000'", errors[0].message)
        self.assertIn("(bad-number.beancount:7)", errors[0].message)

    def test_metadata_number_expr_error_reports_exact_line(self):
        _, errors, _ = parser_mod.parse_string(
            "2000-01-01 open Assets:Something\n  number: 1 / 0\n",
            report_filename="meta.beancount",
            report_firstline=42,
        )
        self.assertEqual(1, len(errors))
        self.assertEqual(43, errors[0].source["lineno"])
        self.assertIn("decimal.DivisionByZero", errors[0].message)
        self.assertIn("(meta.beancount:43)", errors[0].message)

    def test_metadata_number_value_is_decimal(self):
        entries, errors, _ = self.parse(
            """
            2000-01-01 open Assets:Something
              number: 42
            """
        )
        self.assertFalse(errors)
        self.assertEqual(Decimal("42"), entries[0].meta["number"])

    def test_price_number_expr(self):
        entries, errors, _ = parser_mod.parse_string("2000-01-01 price EUR 1 + 2 USD")
        self.assertFalse(errors)
        self.assertEqual(Decimal("3"), entries[0].amount.number)

        _, errors, _ = parser_mod.parse_string(
            "2000-01-01 price EUR 1 / 0 USD",
            report_filename="price.beancount",
        )
        self.assertEqual(1, len(errors))
        self.assertIn("decimal.DivisionByZero", errors[0].message)


if __name__ == "__main__":
    unittest.main()
