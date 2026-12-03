class LazyGettext:
    """Defers a translation until it is rendered."""


def get_text_alias(source: str) -> str:
    return source


_ = get_text_alias
_lt = LazyGettext
