from collections import defaultdict
from datetime import date


def format_amount(amount, currency=None) -> str:
    """Formats an amount for display in the given currency."""
    return str(amount)


def next_workday(day: date) -> date:
    return day


def groupby(iterable, key=None):
    """Groups `iterable` by the value of `key`."""
    if key is None:
        key = lambda arg: arg
    groups = defaultdict(list)
    for elem in iterable:
        groups[key(elem)].append(elem)
    return groups.items()


def groups_of(records, size=10):
    """Splits records into groups of at most `size`."""
    return [records]


class Collector:
    capacity: int = 10
    """How much the collector holds."""

    def __init__(self, name):
        self.name = name

    def flush(self) -> str:
        """Empties the collector and returns what it held."""
        return self.name

    @classmethod
    def gather(cls, name) -> str:
        """Collects `name` without an instance."""
        return name

    @staticmethod
    def blank() -> str:
        return ''
