"""Automatic padding of gaps between entries."""

__copyright__ = "Copyright (C) 2013-2017, 2020, 2024-2025  Martin Blais"
__license__ = "GNU GPLv2"

import collections
import copy
from decimal import Decimal
from typing import NamedTuple

from beancount.core import account
from beancount.core import amount
from beancount.core import data
from beancount.core import flags
from beancount.core import inventory
from beancount.core import position
from beancount.core.number import ZERO
from beancount.ops import balance

__plugins__ = ("pad",)


class PadError(NamedTuple):
    """Represents an error encountered during padding."""

    source: data.Meta
    message: str
    entry: data.Pad


class _Check(NamedTuple):
    """A balance check that may insert padding at an earlier Pad directive."""

    # The active pad, and its index in the list of entries.
    pad: data.Pad
    pad_index: int

    # The balance check, and its index in the list of entries.
    balance: data.Balance
    balance_index: int

    # The contents of the account and its children just before the check, without
    # any of the padding.
    inventory: inventory.Inventory


def pad(entries, options_map):
    """Insert transaction entries for to fulfill a subsequent balance check.

    Synthesize and insert Transaction entries right after Pad entries in order
    to fulfill checks in the padded accounts. Returns a new list of entries.
    Note that this doesn't pad across parent-child relationships, it is a very
    simple kind of pad. (I have found this to be sufficient in practice, and
    simpler to implement and understand.)

    The source account of a pad may be padded itself. The amount inserted for a
    check accounts for all the padding inserted before it, whichever account
    that padding is for.

    Furthermore, this pads for a single currency only, that is, balance checks
    are specified only for one currency at a time, and pads will only be
    inserted for those currencies.

    Args:
      entries: A list of directives.
      options_map: A parser options dict.
    Returns:
      A new list of directives, with Pad entries inserted, and a list of new
      errors produced.
    """
    pad_errors = []

    # A dict of pad -> list of entries to be inserted.
    new_entries = {id(entry): [] for entry in entries if isinstance(entry, data.Pad)}
    if not new_entries:
        return list(entries), pad_errors

    checks = _find_checks(entries)
    amounts = _compute_amounts(checks, options_map)
    for check, number in zip(checks, amounts, strict=True):
        if not number:
            continue
        check_amount = check.balance.amount

        # Note: we decide that it's an error to try to pad positions at cost; we
        # check here that all the existing positions with that currency have no
        # cost.
        for position_ in check.inventory.get_positions():
            if (
                position_.units.currency == check_amount.currency
                and position_.cost is not None
            ):
                pad_errors.append(
                    PadError(
                        check.balance.meta,
                        "Attempt to pad an entry with cost for balance: {}".format(
                            check.inventory
                        ),
                        check.pad,
                    )
                )

        # Synthesize a new transaction entry for the difference, for later
        # insertion after the active pad.
        new_entries[id(check.pad)].append(_create_padding(check, number))

    # Insert the newly created entries right after the pad entries that created them.
    padded_entries = []
    for entry in entries:
        padded_entries.append(entry)
        if isinstance(entry, data.Pad):
            entry_list = new_entries[id(entry)]
            if entry_list:
                padded_entries.extend(entry_list)
            else:
                # Generate errors on unused pad entries.
                pad_errors.append(PadError(entry.meta, "Unused Pad entry", entry))

    return padded_entries, pad_errors


def _find_checks(entries):
    """Find the balance checks that a Pad directive applies to.

    This is the first check of each currency that follows the pad, on the very
    account of the pad. Checks on its child accounts do not count.

    Args:
      entries: A list of directives.
    Returns:
      A list of _Check instances, in the order of the balance checks.
    """
    # The running balance of each padded account, including its children.
    balances = {
        entry.account: inventory.Inventory()
        for entry in entries
        if isinstance(entry, data.Pad)
    }

    # The padded accounts that a posting to an account contributes to.
    padded_parents = {}

    # The last encountered pad of each account and its index, and the currencies
    # already checked since then.
    active_pads = {}
    checked_currencies = {}

    checks = []
    for index, entry in enumerate(entries):
        if isinstance(entry, data.Transaction):
            for posting in entry.postings:
                parents = padded_parents.get(posting.account)
                if parents is None:
                    parents = padded_parents[posting.account] = [
                        parent
                        for parent in account.parents(posting.account)
                        if parent in balances
                    ]
                for parent in parents:
                    balances[parent].add_position(posting)

        elif isinstance(entry, data.Pad):
            # Mark this newly encountered pad as active and allow all currencies
            # to be padded again.
            active_pads[entry.account] = (entry, index)
            checked_currencies[entry.account] = set()

        elif isinstance(entry, data.Balance) and entry.account in active_pads:
            # Further checks in the same currency should not pad it again.
            currency = entry.amount.currency
            if currency not in checked_currencies[entry.account]:
                checked_currencies[entry.account].add(currency)
                checks.append(
                    _Check(
                        *active_pads[entry.account],
                        entry,
                        index,
                        copy.copy(balances[entry.account]),
                    )
                )

    return checks


def _compute_amounts(checks, options_map):
    """Compute the amounts to insert in order to fulfill the given checks.

    Padding is inserted at the pad but its amount depends on the later check.
    Another account may be checked in between, so the amounts cannot always be
    computed in the order of the checks. Compute those that a check needs first.

    Accounts that pad each other over the same period cannot be solved in general,
    because padding only moves an amount between them. The padding that closes
    such a cycle is taken as zero, and the balance checks report what is left.

    Args:
      checks: A list of _Check instances, in the order of the balance checks.
      options_map: A parser options dict.
    Returns:
      A list of Decimal numbers, one for each check, zero if no padding is needed.
    """
    # For each account and currency, the padding that is yet to be added to its
    # total, as (pad index, check index, sign of the change) in the order of the
    # pads, and the total of the padding of the checks processed so far.
    pending = collections.defaultdict(list)
    totals = collections.defaultdict(Decimal)

    # For each check, the items of the above that its padding belongs to.
    changes = []

    checked_accounts = {check.balance.account for check in checks}
    for index, check in enumerate(checks):
        account_parents = set(account.parents(check.pad.account))
        source_parents = set(account.parents(check.pad.source_account))
        check_changes = []
        for sign, parents in (
            (1, account_parents - source_parents),
            (-1, source_parents - account_parents),
        ):
            for parent in parents & checked_accounts:
                key = (parent, check.balance.amount.currency)
                item = (check.pad_index, index, sign)
                pending[key].append(item)
                check_changes.append((key, item))
        changes.append(check_changes)
    for items in pending.values():
        items.sort()

    amounts = {}

    def dependencies(index):
        """List the checks whose padding is part of this check's total, with a sign."""
        check = checks[index]
        dependencies_ = []
        for pad_index, other_index, sign in pending[
            (check.balance.account, check.balance.amount.currency)
        ]:
            if pad_index > check.balance_index:
                break
            if other_index != index:
                dependencies_.append((other_index, sign))
        return dependencies_

    def compute(index):
        # Go through the dependencies depth-first. This doesn't recurse, because a
        # chain of pads can be longer than the recursion limit. The zeros break cycles.
        amounts[index] = ZERO
        stack = [(index, iter(dependencies(index)))]
        while stack:
            index, others = stack[-1]
            missing = next((other for other, _ in others if other not in amounts), None)
            if missing is not None:
                amounts[missing] = ZERO
                stack.append((missing, iter(dependencies(missing))))
                continue
            stack.pop()

            check = checks[index]
            expected = check.balance.amount
            number = check.inventory.get_currency_units(expected.currency).number
            number += totals[(check.balance.account, expected.currency)]
            for other, sign in dependencies(index):
                number += sign * amounts[other]

            # Use the specified tolerance or automatically infer it.
            tolerance = balance.get_balance_tolerance(check.balance, options_map)
            if abs(number - expected.number) > tolerance:
                amounts[index] = expected.number - number

    for index, check_changes in enumerate(changes):
        if index not in amounts:
            compute(index)
        for key, item in check_changes:
            totals[key] += item[-1] * amounts[index]
            pending[key].remove(item)

    return [amounts[index] for index in range(len(checks))]


def _create_padding(check, number):
    """Create the transaction that a Pad directive inserts for a balance check.

    Args:
      check: An instance of _Check.
      number: A Decimal, the number of units to add to the padded account.
    Returns:
      A Transaction directive.
    """
    # Our padding lot is without cost by default.
    check_amount = check.balance.amount
    diff_position = position.Position.from_amounts(
        amount.Amount(number, check_amount.currency)
    )
    return data.Transaction(
        check.pad.meta.copy(),
        check.pad.date,
        flags.FLAG_PADDING,
        None,
        "(Padding inserted for Balance of {} for difference {})".format(
            check_amount, diff_position
        ),
        data.EMPTY_SET,
        data.EMPTY_SET,
        [
            data.Posting(account_, position_.units, None, None, None, check.balance.meta)
            for account_, position_ in (
                (check.pad.account, diff_position),
                (check.pad.source_account, -diff_position),
            )
        ],
    )
