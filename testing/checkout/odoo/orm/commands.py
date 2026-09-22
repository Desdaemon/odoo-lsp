class Command:
    """Commands for x2many writes."""

    @classmethod
    def create(cls, values) -> tuple:
        return (0, 0, values)
