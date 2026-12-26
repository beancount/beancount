__copyright__ = "Copyright (C) 2014-2025  Martin Blais"
__license__ = "GNU GPLv2"

import collections
import contextlib
import io
import os
import stat
import tempfile

import click
import regex

from beancount.core import account
from beancount.core import amount
from beancount.parser.version import VERSION

POSTING_ACCOUNT_RE = rf"(?:[*!&#?%A-Z][ \t]+)?{account.ACCOUNT_RE}"

NUMBER_RE = r"[-+]?\s*[\d,]+(?:\.\d*)?"
PARENTHESIZED_BINARY_OP_RE = rf"\({NUMBER_RE}\s*[-+*/]\s*{NUMBER_RE}\)"


def ends_in_string(line, in_string):
    """Determine whether a string is still open at the end of a line.

    Quotes in comments and in the lines the parser ignores (e.g. Org-mode headings)
    don't delimit strings.

    Args:
      line: A string, a line of Beancount input.
      in_string: A boolean, true if the line starts inside a multiline string.
    Returns:
      A boolean, true if the next line starts inside a multiline string.
    """
    if not in_string and line.startswith(("*", ":", "#", "!", "&", "?", "%")):
        return False
    for match in regex.finditer(r'\\.|[";]', line):
        token = match.group()
        if token == '"':
            in_string = not in_string
        elif token == ";" and not in_string:
            break
    return in_string


def align_beancount(contents, prefix_width=None, num_width=None, currency_column=None):
    """Reformat Beancount input to align all the numbers at the same column.

    Args:
      contents: A string, Beancount input syntax to reformat.
      prefix_width: An integer, the width in characters to render the account
        name to. If this is not specified, a good value is selected
        automatically from the contents of the file.
      num_width: An integer, the width to render each number. If this is not
        specified, a good value is selected automatically from the contents of
        the file.
      currency_column: An integer, the column at which to align the currencies.
        If given, this overrides the other options.
    Returns:
      A string, reformatted Beancount input with all the numbers aligned.
      No other changes than whitespace changes should be present between that
      return value and the input contents.

    """
    # Find all lines that have a number in them and calculate the maximum length
    # of the stripped prefix and the number.
    match_pairs = []
    in_multiline_string = False
    protected_lines = set()
    for index, line in enumerate(contents.splitlines()):
        if in_multiline_string:
            protected_lines.add(index)
            match_pairs.append((line, None, None))
        else:
            match = regex.match(
                rf'(^\d[^";]*?|\s+{POSTING_ACCOUNT_RE})\s+'
                rf"({PARENTHESIZED_BINARY_OP_RE}|{NUMBER_RE})\s+"
                rf"((?:{amount.CURRENCY_RE})\b.*)",
                line,
            )
            if match:
                prefix, number, rest = match.groups()
                match_pairs.append((prefix, number, rest))
            else:
                match_pairs.append((line, None, None))

        in_multiline_string = ends_in_string(line, in_multiline_string)

    # Normalize whitespace before lines that have some indent and an account
    # name.
    norm_match_pairs = normalize_indent_whitespace(match_pairs, protected_lines)

    if currency_column:
        output = io.StringIO()
        for prefix, number, rest in norm_match_pairs:
            if number is None:
                output.write(prefix)
            else:
                num_of_spaces = currency_column - len(prefix) - len(number) - 4
                spaces = " " * num_of_spaces
                output.write(prefix + spaces + "  " + number + " " + rest)
            output.write("\n")
        return output.getvalue()

    # Compute the maximum widths.
    filtered_pairs = [
        (prefix, number) for prefix, number, _ in match_pairs if number is not None
    ]

    if filtered_pairs:
        max_prefix_width = max(len(prefix) for prefix, _ in filtered_pairs)
        max_num_width = max(len(number) for _, number in filtered_pairs)
    else:
        max_prefix_width = 0
        max_num_width = 0

    # Use user-supplied overrides, if available
    if prefix_width:
        max_prefix_width = prefix_width
    if num_width:
        max_num_width = num_width

    # Create a format that will admit the maximum width of all prefixes equally.
    line_format = "{{:<{prefix_width}}}  {{:>{num_width}}} {{}}".format(
        prefix_width=max_prefix_width, num_width=max_num_width
    )

    # Process each line to an output buffer.
    output = io.StringIO()
    for prefix, number, rest in norm_match_pairs:
        if number is None:
            output.write(prefix)
        else:
            prefix = prefix.rstrip()
            if len(number) > max_num_width:
                # A number wider than the number column would push its currency
                # to the right. Take the extra width from the gap before it
                # instead, keeping at least two spaces, so currencies stay aligned.
                gap = max(
                    2, max_prefix_width + 2 + max_num_width - len(prefix) - len(number)
                )
                output.write(f"{prefix}{' ' * gap}{number} {rest}")
            else:
                output.write(line_format.format(prefix, number, rest))
        output.write("\n")
    formatted_contents = output.getvalue()

    # Ensure that the file before and after have only whitespace differences.
    # This is a sanity check, to make really sure we never change anything but whitespace,
    # so it's safe.
    # open('/tmp/before', 'w').write(regex.sub(r'[ \t]+', ' ', contents))
    # open('/tmp/after', 'w').write(regex.sub(r'[ \t]+', ' ', formatted_contents))
    old_stripped = regex.sub(r"[ \t\n]+", " ", contents.rstrip())
    new_stripped = regex.sub(r"[ \t\n]+", " ", formatted_contents.rstrip())
    assert old_stripped == new_stripped, (old_stripped, new_stripped)

    return formatted_contents


# Note: This is generic, could be moved to utils.
def compute_most_frequent(iterable):
    """Compute the frequencies of the given elements and return the most frequent.

    Args:
      iterable: A collection of hashable elements.
    Returns:
      The most frequent element. If there are no elements in the iterable,
      return None.
    """
    frequencies = collections.Counter(iterable)
    if not frequencies:
        return None
    counts = sorted((count, element) for element, count in frequencies.items())
    # Note: In case of a tie, this chooses the longest width.
    # We could eventually make this an option.
    return counts[-1][1]


def normalize_indent_whitespace(match_pairs, protected_lines=()):
    """Normalize whitespace before lines that have some indent and an account name.

    Args:
      match_pairs: A list of (prefix, number, rest) tuples.
      protected_lines: Indices of lines inside multiline strings, whose
        indentation must not be changed or used to infer posting indentation.
    Returns:
      Another list of (prefix, number, rest) tuples, where prefix may have been
      adjusted with a different whitespace prefix.
    """
    # Compute most frequent account name prefix.
    match_posting = regex.compile(r"([ \t]+)({}.*)".format(POSTING_ACCOUNT_RE)).match
    width = compute_most_frequent(
        len(match.group(1))
        for match in (
            match_posting(prefix)
            for index, (prefix, _, _) in enumerate(match_pairs)
            if index not in protected_lines
        )
        if match is not None
    )
    norm_format = " " * (width or 0) + "{}"

    # Make the necessary adjustments.
    adjusted_pairs = []
    for index, tup in enumerate(match_pairs):
        prefix, number, rest = tup
        match = None if index in protected_lines else match_posting(prefix)
        if match is not None:
            tup = (norm_format.format(match.group(2)), number, rest)
        adjusted_pairs.append(tup)
    return adjusted_pairs


def write_file(filename, contents):
    """Replace existing regular files only after writing and closing succeed."""
    if filename == "-" or not os.path.isfile(filename):
        with click.open_file(filename, mode="w", encoding="utf-8") as output:
            output.write(contents)
        return

    filename = os.path.realpath(filename)
    file_stat = os.stat(filename)

    # Check write permission without truncating the destination.
    descriptor = os.open(filename, os.O_WRONLY)
    os.close(descriptor)
    output = tempfile.NamedTemporaryFile(
        mode="w", encoding="utf-8", dir=os.path.dirname(filename), delete=False
    )
    try:
        with output:
            output.write(contents)
        os.chmod(output.name, stat.S_IMODE(file_stat.st_mode))
        os.replace(output.name, filename)
    finally:
        with contextlib.suppress(FileNotFoundError):
            os.unlink(output.name)


@click.command()
@click.argument(
    "filenames", nargs=-1, type=click.Path(exists=True, dir_okay=False, allow_dash=True)
)
@click.option(
    "--output",
    "-o",
    type=click.Path(dir_okay=False, allow_dash=True, readable=False),
    default="-",
    help="Output file.",
)
@click.option("--prefix-width", "-w", type=int, help="Force fixed prefix width.")
@click.option("--num-width", "-W", type=int, help="Force fixed numbers width.")
@click.option("--currency-column", "-c", type=int, help="Align currencies to this column.")
@click.option("--in-place", "-i", is_flag=True, help="Edit files in place.")
@click.version_option(message=VERSION)
def main(filenames, output, prefix_width, num_width, currency_column, in_place):
    """Automatically format a Beancount ledger.

    This reformats a beancount or ledger input file so that the
    amounts in the postings are all aligned to the same column.

    If the alignment is not specified with the --currency-column
    option, it is determined automatically from the maximum length of
    the account names and of the numerical part of the transaction
    amounts in the input file. The automatically determined widths can
    be overridden with the --prefix-width and --num-width options
    respectively.

    Existing regular files are replaced atomically. Symlinks are followed, but other
    hard links keep the previous contents. Permission bits are preserved;
    other file metadata may change.

    Note: this tool does not parse the Beancount ledger. It simply
    uses regular expressions and text manipulations to do its work.

    """
    if len(filenames) == 1 and not in_place:
        with click.open_file(filenames[0], encoding="utf-8") as file:
            contents = file.read()

        formatted_contents = align_beancount(
            contents, prefix_width, num_width, currency_column
        )

        write_file(output, formatted_contents)
    elif len(filenames) > 1 and not in_place and output:
        ctx = click.get_current_context()
        click.echo(ctx.command.get_usage(ctx), err=True)
        click.echo(
            f"Try {ctx.command_path} {ctx.command.get_help_option_names(ctx)[0]} for help.",
            err=True,
        )
        click.echo(
            "\nError: Output option can only be used with a single FILENAME. Try in-place option instead.",
            err=True,
        )
        ctx.exit(2)
    elif len(filenames) >= 1 and in_place:
        if "-" in filenames:
            raise click.UsageError("Cannot format standard input in place.")
        for filename in filenames:
            with click.open_file(filename, encoding="utf-8") as file:
                contents = file.read()
            formatted_contents = align_beancount(
                contents, prefix_width, num_width, currency_column
            )
            write_file(filename, formatted_contents)
    elif not filenames:
        ctx = click.get_current_context()
        click.echo(ctx.command.get_usage(ctx), err=True)
        click.echo(
            f"Try {ctx.command_path} {ctx.command.get_help_option_names(ctx)[0]} for help.",
            err=True,
        )
        click.echo("\nError: At least one FILENAME is required.", err=True)
        ctx.exit(2)
    else:
        ctx = click.get_current_context()
        click.echo(ctx.command.get_usage(ctx), err=True)
        click.echo(
            f"Try {ctx.command_path} {ctx.command.get_help_option_names(ctx)[0]} for help.",
            err=True,
        )
        click.echo("\nError: Invalid combination of arguments and options", err=True)
        ctx.exit(2)


if __name__ == "__main__":
    main()
