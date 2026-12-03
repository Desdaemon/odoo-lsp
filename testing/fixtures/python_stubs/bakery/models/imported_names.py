import collections.abc
#      ^hover (module) collections
#                  ^hover (module) collections.abc
import os.path
#         ^hover (module) os.path
from typing import TYPE_CHECKING
#    ^hover (module) typing
from collections import OrderedDict
#                       ^hover (class) OrderedDict[_KT, _VT]() +7 overloads
from collections import defaultdict
#                       ^hover (class) defaultdict[_KT, _VT]() +7 overloads
from collections import Counter
#                       ^hover (class) Counter[_T](iterable: None = ...) +3 overloads
import datetime as clock
#      ^hover (module) datetime
#                  ^hover (module) datetime
from os.path import join as here
#                           ^hover (variable) here: Callable[..., str]

from odoo import models


class Almond(models.Model):
    _name = 'bakery.almond'

    def toasted(self):
        return TYPE_CHECKING
        #      ^hover (variable) TYPE_CHECKING: Final[bool]

    def ground(self):
        return clock.date
        #      ^hover (module) datetime

    def shelled(self):
        return os.getcwd
        #         ^hover (function) def getcwd() -> str

    def sorted(self):
        return collections.abc
        #      ^hover (module) collections

    def chopped(self):
        return collections.abc
        #                  ^hover (module) collections.abc

    def blanched(self):
        return abc.ABCMeta
        #      ^hover None

    def strained(self):
        return os.path.commonpath
        #              ^hover (function) def commonpath(paths: Iterable[LiteralString]) -> LiteralString +2 overloads

    def steeped(self):
        return re.search
        #         ^hover None
