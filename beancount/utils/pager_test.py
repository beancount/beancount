"""Tests for pager code."""

__copyright__ = "Copyright (C) 2014-2017, 2019, 2024-2025  Martin Blais"
__license__ = "GNU GPLv2"

import unittest

from beancount.utils import pager
from beancount.utils import test_utils


class TestPager(unittest.TestCase):
    def test_pager_nothreshold(self):
        with test_utils.capture() as stdout:
            with pager.ConditionalPager("/bin/cat") as file:
                file.write("TEST")
        self.assertEqual("TEST", stdout.getvalue())

    def test_pager_threshold_below(self):
        with test_utils.capture() as stdout:
            with pager.ConditionalPager("/bin/cat", 20) as file:
                file.write("TEST")
        self.assertEqual("TEST", stdout.getvalue())

    def test_pager_threshold_above(self):
        with test_utils.capture() as stdout:
            with pager.ConditionalPager("/bin/cat", 20) as file:
                for _ in range(21):
                    file.write("TEST\n")
        self.assertRegex(stdout.getvalue(), "TEST\nTEST\n")

    def test_pager_exit_propagates_exception_directly(self):
        with test_utils.capture():
            cm = pager.ConditionalPager("/bin/cat", 20)
            cm.__enter__()
            self.assertFalse(cm.__exit__(ValueError, ValueError("boom"), None))

    def test_pager_exit_absorbs_broken_pipe_in_body(self):
        with test_utils.capture():
            with pager.ConditionalPager("/bin/cat", 20):
                raise BrokenPipeError("closed")

    def test_pager_exit_broken_pipe_on_flush_reaps_pipe(self):
        events = []

        class BrokenFile:
            def flush(self):
                events.append("flush")
                raise BrokenPipeError("closed on flush")

            def close(self):
                events.append("close")
                raise BrokenPipeError("closed on close")

        class FakePipe:
            def wait(self):
                events.append("wait")
                return 0

        with test_utils.capture():
            with pager.ConditionalPager("/bin/cat", 20) as cm:
                cm.file = BrokenFile()
                cm.pipe = FakePipe()

        self.assertEqual(["flush", "close", "wait"], events)

    def test_pager_exit_broken_pipe_on_flush_propagates_body_error(self):
        events = []

        class BrokenFile:
            def flush(self):
                events.append("flush")
                raise BrokenPipeError("closed on flush")

            def close(self):
                events.append("close")
                raise BrokenPipeError("closed on close")

        class FakePipe:
            def wait(self):
                events.append("wait")
                return 0

        with test_utils.capture():
            with self.assertRaisesRegex(ValueError, "boom"):
                with pager.ConditionalPager("/bin/cat", 20) as cm:
                    cm.file = BrokenFile()
                    cm.pipe = FakePipe()
                    raise ValueError("boom")

        self.assertEqual(["flush", "close", "wait"], events)

    def test_pager_exit_waits_on_close_error(self):
        events = []

        class FailingCloseFile:
            def flush(self):
                events.append("flush")

            def close(self):
                events.append("close")
                raise OSError("close failed")

        class FakePipe:
            def wait(self):
                events.append("wait")
                return 0

        with test_utils.capture():
            with self.assertRaisesRegex(OSError, "close failed"):
                with pager.ConditionalPager("/bin/cat", 20) as cm:
                    cm.file = FailingCloseFile()
                    cm.pipe = FakePipe()

        self.assertEqual(["flush", "close", "wait"], events)


if __name__ == "__main__":
    unittest.main()
