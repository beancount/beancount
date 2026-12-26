__copyright__ = "Copyright (C) 2015-2017, 2019-2020, 2024-2025  Martin Blais"
__license__ = "GNU GPLv2"


import os
import unittest

import pytest

from beancount.parser import _parser
from beancount.parser import hashsrc

pytestmark = pytest.mark.skipif(
    os.environ.get("BEANCOUNT_PARSER_BACKEND", "rust") != "c",
    reason="requires the C parser backend",
)


class TestHashSource(unittest.TestCase):
    def test_hash_parser_source_files(self):
        source_hash = hashsrc.hash_parser_source_files()
        self.assertTrue(isinstance(source_hash, str))
        self.assertEqual(32, len(source_hash))

    def test_check_parser_source_files(self):
        self.assertTrue(len(_parser.SOURCE_HASH) >= 32)
        hashsrc.check_parser_source_files(_parser)


if __name__ == "__main__":
    unittest.main()
