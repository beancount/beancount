"""Beancount syntax parser.

IMPORTANT: The parser (and its grammar builder) produces "incomplete"
Transaction objects. This means that some of the data can be found missing from
the output of the parser and some of the data types vary slightly. Missing
components are replaced not by None, but by a special constant 'NA' which helps
diagnose problems if a user inadvertently attempts to work on an incomplete
posting instead of a complete one. Those incomplete entries are then run through
the "booking" routines which do two things simultaneously:

1. They find matching lots for reducing inventory positions, and
2. They interpolate missing numbers.

In doing so they normalize the entries to "complete" entries by converting a
position/lot's "cost" attribute from a CostSpec to a Cost. A Cost is similar to
an Amount in that it shares "number" and "currency" attributes, but also has a
label and a lot date. A CostSpec is similar to a Cost, but has all optional
data; it consists in a specification for matching against a particular inventory
lot.

Other parts of a posting may also be missing, not just parts of the cost.
Leaving out some parts of the input is used to invoke interpolation, to tell
Beancount to automatically compute the missing numbers (if possible).

Missing components will be set to the special value
"beancount.core.number.MISSING" until inventory booking and number interpolation
have been completed. The "MISSING" value should never appear in completed, loaded
transaction postings.

For instance, all of the units may be missing:

  INPUT: Assets:Account
  posting.units = MISSING

Or just the number of the units:

  INPUT: Assets:Account                    USD
  posting.units = Amount(MISSING, "USD")

You must always specify the currency.

If a price annotation is simply absent, it appears as None:

  INPUT: Assets:Account                 2 MXN
  posting.price = None

However, you may indicate that there is a price but have Beancount compute it
automatically:

  INPUT: Assets:Account                 2 MXN @
  posting.price = Amount(MISSING, MISSING)

Indicating the conversion currency is also possible (and recommended):

  INPUT: Assets:Account                 2 MXN @ USD
  posting.price = Amount(MISSING, "USD")

If a cost specification is provided, a "cost" attribute it set but it does not
refer to a Cost instance (as in complete entries) but rather to a CostSpec
instance. Some of the fields of a CostSpec may be MISSING if they were not
specified in the input. For example:

  INPUT: Assets:Account  1 HOOL {100 # 5 USD}
  posting.cost = CostSpec(Decimal("100"), Decimal("5"), "USD", None, None, False))

Note how we never consider the label of date override to be MISSING; this is
because those inputs are optional: A missing label is simply left unset in the
computed Cost, and a missing date override uses the date of the transaction
that contains the posting.

You can indicate that there is a total number to be filled in like this:

  INPUT: Assets:Account  1 HOOL {100 # USD}
  posting.cost = CostSpec(Decimal("100"), MISSING, "USD", None, None, False))

This is in contrast to the total value simple not being used:

  INPUT: Assets:Account  1 HOOL {100 USD}
  posting.cost = CostSpec(Decimal("100"), None, "USD", None, None, False))

Both per-unit and total numbers may be omitted as well, in which case, only the
number-per-unit portion of the CostSpec will appear as MISSING:

  INPUT: Assets:Account  1 HOOL {USD}
  posting.cost = CostSpec(MISSING, None, "USD", None, None, False))

And furthermore, all the cost basis may be missing:

  INPUT: Assets:Account  1 HOOL {}
  posting.cost = CostSpec(MISSING, None, MISSING, None, None, False))

If you ask for the lots to be merged, you get this:

  INPUT: Assets:Account  1 HOOL {*}
  posting.cost = CostSpec(MISSING, None, MISSING, None, None, True))

The numbers have to be computed by Beancount, so we output this with MISSING
values.

Of course, you can provide only the non-basis information, like just the date
or label:

  INPUT: Assets:Account  1 HOOL {2015-09-21}
  posting.cost = CostSpec(MISSING, None, MISSING, date(2015, 9, 21), None, True)

See the test beancount.parser.grammar_test.TestIncompleteInputs for examples and
corresponding expected values.
"""

from __future__ import annotations

__copyright__ = "Copyright (C) 2013-2018, 2020-2022, 2024-2026  Martin Blais"
__license__ = "GNU GPLv2"

import codecs
import contextlib
import functools
import inspect
import io
import os
import sys
import textwrap
from typing import TYPE_CHECKING
from typing import Any

from beancount.core import data
from beancount.core.number import MISSING
from beancount.parser import _rust
from beancount.parser import grammar
from beancount.parser import printer
from beancount.parser.grammar import DeprecatedError  # noqa: F401
from beancount.parser.grammar import ParserError  # noqa: F401
from beancount.parser.grammar import ParserSyntaxError  # noqa: F401

if TYPE_CHECKING:
    from typing import BinaryIO

    from beancount.loader import OptionsMap


def is_posting_incomplete(posting) -> bool:
    """Detect the presence of any elided amounts in a Posting.

    If any of the possible amounts are missing, this returns True.

    Args:
      posting: A posting instance.
    Returns:
      A boolean, true if there are some missing portions of any postings found.
    """
    units = posting.units
    if units is MISSING or units.number is MISSING or units.currency is MISSING:
        return True
    price = posting.price
    if (
        price is MISSING
        or price is not None
        and (price.number is MISSING or price.currency is MISSING)
    ):
        return True
    cost = posting.cost
    if cost is not None and (
        cost.number_per is MISSING
        or cost.number_total is MISSING
        or cost.currency is MISSING
    ):
        return True
    return False


def is_entry_incomplete(entry: data.Directive) -> bool:
    """Detect the presence of elided amounts in Transactions.

    Args:
      entry: A directive.
    Returns:
      A boolean, true if there are some missing portions of any postings found.
    """
    if isinstance(entry, data.Transaction):
        if any(is_posting_incomplete(posting) for posting in entry.postings):
            return True
    return False


def _normalize_filename(file: Any, report_filename: str | None) -> str:
    if report_filename is not None:
        return report_filename
    if file == "-":
        return "<stdin>"
    if isinstance(file, str):
        return file
    name = getattr(file, "name", None)
    if name:
        return str(name)
    return "<string>"


def _as_text(value: str | bytes | None):
    if value is None:
        return "", None
    if isinstance(value, bytes):
        try:
            return value.decode("utf8"), None
        except UnicodeDecodeError as exc:  # pragma: no cover - exercised via parser tests
            return None, exc
    if isinstance(value, str):
        return value, None
    return str(value), None


def _decode_error(filename: str, lineno: int, exc: UnicodeDecodeError):
    meta = data.new_metadata(filename, lineno)
    message = f"{exc.__class__.__name__}: {exc}"
    error = grammar.ParserError(meta, message)
    return [], [error], _rust.build_options_map(filename)


def _parse_with_rust(text: str, filename: str, report_firstline: int):
    prefix = "\n" * (report_firstline - 1) if report_firstline > 1 else ""
    return _rust.parse_string(f"{prefix}{text}", filename)


_PARSER_BACKEND_ENV = "BEANCOUNT_PARSER_BACKEND"


def get_parser_backend() -> str:
    backend = os.environ.get(_PARSER_BACKEND_ENV, "rust").strip().lower()
    if backend not in {"rust", "c"}:
        raise ValueError(
            f"Invalid {_PARSER_BACKEND_ENV}={backend!r}; expected 'rust' or 'c'"
        )
    return backend


def _parse_file_with_c(
    file: str | io.IOBase,
    report_filename: str | None,
    report_firstline: int,
    debug: bool,
    **kw: Any,
) -> tuple[data.Directives, list[data.BeancountError], OptionsMap]:
    from beancount.parser import _parser  # noqa: PLC0415

    with contextlib.ExitStack() as ctx:
        if file == "-":
            file_io: io.IOBase | BinaryIO = sys.stdin.buffer
        elif not isinstance(file, io.IOBase):
            file_io = ctx.enter_context(open(file, "rb"))
        else:
            file_io = file
        builder = grammar.Builder()
        parser = _parser.Parser(builder, debug=debug)
        parser.parse(file_io, filename=report_filename, lineno=report_firstline, **kw)
    return builder.finalize()


def parse_file(
    file: str | io.IOBase,
    report_filename: str | None = None,
    report_firstline: int = 1,
    encoding: str | None = None,
    debug: bool = False,
    **kw: Any,
) -> tuple[data.Directives, list[data.BeancountError], OptionsMap]:
    """Parse a beancount input file and return Ledger with the list of
    transactions and tree of accounts.

    Args:
      file: file object or path to the file to be parsed.
      report_filename: A string, the name of the file to use in the error reports.
      report_firstline: An integer, the line number of the first line of the file.
      encoding: A string, the encoding to use for the file.
      debug: A boolean, true if the parser should output debug information.
      **kw: retained for API compatibility; ignored by the Rust parser.
    Returns:
      A tuple of (
      list of entries parsed in the file,
      list of errors that were encountered during parsing, and
      a dict of the option values that were parsed from the file.)
    """
    if encoding is not None and codecs.lookup(encoding).name != "utf-8":
        raise ValueError("Only UTF-8 encoded files are supported.")
    if file is None:
        raise TypeError("file must be a filename or file object, not None")

    if get_parser_backend() == "c":
        return _parse_file_with_c(file, report_filename, report_firstline, debug, **kw)

    filename = _normalize_filename(file, report_filename)

    # The Rust extension can read from a filename directly.
    # Preserve compatibility for stdin, file objects, and non-1 firstline.
    if file != "-" and not isinstance(file, io.IOBase) and report_firstline == 1:
        _ = debug
        _ = kw
        return _rust.load_file(filename)

    with contextlib.ExitStack() as ctx:
        if file == "-":
            file_io: io.IOBase | BinaryIO = sys.stdin.buffer
        # It would be more appropriate here to check for io.RawIOBase but
        # that does not work for io.BytesIO despite it implementing the
        # readinto() method.
        elif not isinstance(file, io.IOBase):
            file_io = ctx.enter_context(open(file, "rb"))
        else:
            file_io = file
        raw = file_io.read()

    text, decode_error = _as_text(raw)
    if decode_error:
        return _decode_error(filename, report_firstline, decode_error)

    # The Rust parser does not expose a debug mode yet, but we keep the
    # argument for API compatibility.
    _ = debug
    _ = kw

    return _parse_with_rust(text, filename, report_firstline)


def parse_string(
    string: str | bytes = "",
    report_filename: str | None = None,
    dedent: bool = False,
    report_firstline: int = 1,
    **kw: Any,
) -> tuple[data.Directives, list[data.BeancountError], OptionsMap]:
    """Parse a beancount input string and return Ledger with the list of
    transactions and tree of accounts.

    Args:
      string: A string or bytes, the contents to be parsed.
      report_filename: A string, the source filename from which this string
        has been extracted, if any. This is stored in the metadata of the
        parsed entries.
      dedent: Whether to run textwrap.dedent() on the string before parsing.
      report_firstline: An integer, the line number of the first line of the string.
      **kw: retained for API compatibility; ignored by the Rust parser.
    Returns:
      Same as the output of parse_file().
    """
    if string is None:
        string = ""

    if get_parser_backend() == "c":
        if dedent and isinstance(string, str):
            string = textwrap.dedent(string)
        as_bytes = string.encode("utf8") if isinstance(string, str) else string
        return parse_file(
            io.BytesIO(as_bytes),
            report_filename=report_filename or "<string>",
            report_firstline=report_firstline,
            **kw,
        )

    filename = report_filename or "<string>"

    if isinstance(string, bytes):
        text, decode_error = _as_text(string)
        if decode_error:
            return _decode_error(filename, report_firstline, decode_error)
    else:
        text = textwrap.dedent(string) if dedent else string

    return _parse_with_rust(text, filename, report_firstline)


def parse_doc(expect_errors=False, allow_incomplete=False):
    """Factory of decorators that parse the function's docstring as an argument.

    Note that the decorators thus generated only run the parser on the tests,
    not the loader, so is no validation, balance checks, nor plugins applied to
    the parsed text.

    Args:
      expect_errors: A boolean or None, with the following semantics,
        True: Expect errors and fail if there are none.
        False: Expect no errors and fail if there are some.
        None: Do nothing, no check.
      allow_incomplete: A boolean, if true, allow incomplete input. Otherwise
        barf if the input would require interpolation. The default value is set
        not to allow it because we want to minimize the features tests depend on.
    Returns:
      A decorator for test functions.
    """

    def decorator(fun):
        """A decorator that parses the function's docstring as an argument.

        Args:
          fun: the function object to be decorated.
        Returns:
          A decorated test function.
        """
        filename = inspect.getfile(fun)
        lines, lineno = inspect.getsourcelines(fun)

        # Skip over decorator invocation and function definition. This
        # is imperfect as it assumes that each consumes exactly one
        # line, but this is by far the most common case, and this is
        # mainly used in test, thus it is good enough.
        lineno += 2

        @functools.wraps(fun)
        def wrapper(self):
            assert fun.__doc__ is not None, "You need to insert a docstring on {}".format(
                fun.__name__
            )
            entries, errors, options_map = parse_string(
                fun.__doc__, report_filename=filename, report_firstline=lineno, dedent=True
            )

            if not allow_incomplete and any(
                is_entry_incomplete(entry) for entry in entries
            ):
                self.fail("parse_doc() may not use interpolation.")

            if expect_errors is not None:
                if expect_errors is False and errors:
                    oss = io.StringIO()
                    printer.print_errors(errors, file=oss)
                    self.fail("Unexpected errors found:\n{}".format(oss.getvalue()))
                elif expect_errors is True and not errors:
                    self.fail("Expected errors, none found:")

            return fun(self, entries, errors, options_map)

        return wrapper

    return decorator


def parse_many(string: str, level: int = 0) -> data.Directives:
    """Parse a string with a snippet of Beancount input and replace vars from caller.

    Args:
      string: A string with some Beancount input.
      level: The number of extra stacks to ignore.
    Returns:
      A list of entries.
    Raises:
      AssertionError: If there are any errors.
    """
    # Get the locals in the stack for the callers and produce the final text.
    frame = inspect.stack()[level + 1]
    varkwds = frame[0].f_locals
    input_string = textwrap.dedent(string.format(**varkwds))

    # Parse entries and check there are no errors.
    entries, errors, __ = parse_string(input_string)
    assert not errors

    return entries


def parse_one(string: str) -> data.Directive:
    """Parse a string with a single Beancount directive and replace vars from caller.

    Args:
      string: A string with some Beancount input.
      level: The number of extra stacks to ignore.
    Returns:
      A single directive.
    Raises:
      AssertionError: If there are any errors.
    """
    entries = parse_many(string, level=1)
    assert len(entries) == 1
    return entries[0]
