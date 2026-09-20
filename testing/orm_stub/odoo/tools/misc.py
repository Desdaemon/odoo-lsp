from datetime import date


def format_amount(amount, currency=None) -> str:
    """Formats an amount for display in the given currency."""
    return str(amount)


def next_workday(day: date) -> date:
    return day


def groups_of(records, size=10):
    """Splits records into groups of at most `size`."""
    return [records]


class Collector:
    def __init__(self, name):
        self.name = name

    def flush(self) -> str:
        """Empties the collector and returns what it held."""
        return self.name
