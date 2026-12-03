import datetime
from collections import Counter
from itertools import groupby
from datetime import date
from datetime import date as baking_day

from odoo import fields, models
from odoo.tools import format_amount, groupby as odoo_groupby
from odoo.tools.misc import Collector, next_workday

def local_groupby(iterable, key=None):
    if key is None:
        key = lambda arg: arg
    groups = defaultdict(list)
    for elem in iterable:
        groups[key(elem)].append(elem)
    return groups.items()


def local_completions(data):
    import json
    what = json.dumps(data)
    #^type str
    #               ^complete dumps
    #               ^hover id:json-dumps-function
    return what


class Bread(models.Model):
    _name = 'bakery.bread'

    name = fields.Char()

    def flavours(self) -> list[str]:
        return []

    def counts(self) -> dict[str, int]:
        return {}

    def tally(self) -> Counter[str]:
        return Counter()

    def baked_on(self) -> date:
        return date.today()

    def best_before(self) -> datetime.date:
        return date.today()

    def proofed_on(self) -> baking_day:
        return date.today()

    def test_stub_calls(self):
        flavours = self.flavours()
        #^type list[str]
        flavour = flavours.pop()
        #^type str

        counts = self.counts()
        #^type dict[str, int]
        count = counts.pop('sourdough')
        #^type int

        tally = self.tally()
        #^type Counter[str]
        entry = tally.popitem()
        #^type Tuple([str, int])

    def test_stub_attributes(self):
        day = self.baked_on()
        #^type date
        year = day.year
        #^type int

        qualified = self.best_before()
        #^type date
        aliased = self.proofed_on()
        #^type date

    def test_operators(self):
        age = self.best_before() - self.baked_on()
        #^type timedelta
        later = self.baked_on() + age
        #^type date

        total = 1 + 2
        #^type int
        label = 'sour' + 'dough'
        #^type str
        records = self + self
        #^type Model("bakery.bread")

    def test_iteration(self):
        for flavour in self.counts():
            flavour
            #^type str

        for letter in 'sourdough':
            letter
            #^type str

    def test_bare_calls(self):
        total = len(self.flavours())
        #^type int
        label = str(123)
        #^type str
        day = date(2024, 1, 1)
        #^type date
        #     ^hover id:datetime-date-constructor
        tally = Counter()
        #^type Counter
        #       ^hover (class) Counter[_T](iterable: None = ...) +3 overloads
        ordered = sorted(self.flavours())
        #^type list[str]
        by_length = sorted(self.flavours(), key=len)
        #^type list[str]

    def test_odoo_sources(self):
        price = format_amount(3)
        #^type str
        #       ^hover (function) def format_amount(amount, currency = ...) -> str
        delivery = next_workday(self.baked_on())
        #^type date
        collector = Collector('sourdough')
        #^type Collector
        held = collector.flush()
        #^type str
        #                ^complete flush
        #                ^hover (method) def flush() -> str
        gathered = Collector.gather('x')
        #^type str
        #                      ^complete gather
        #                      ^hover (method) def gather(name) -> str
        #                      ^def odoo/tools/misc.py:41:5
        blanked = Collector.blank()
        #^type str
        unbound = Collector.flush(collector)
        #^type str
        collector.capacity
        #           ^hover id:collector-capacity-variable
        #           ^def odoo/tools/misc.py:30:5


    def test_groupby(self):
        grouped = groupby(self.flavours())
        #^type groupby[str, str]
        for flavour, group in groupby(self.flavours()):
            flavour
            #^type str
            group
            #^type Iterator[str]

        by_length = groupby(self.flavours(), key=len)
        #^type groupby[int, str]
        for (flavor, length), batch in groupby(self.flavours(), key=lambda it: (it, len(it))):
            #^type str
            #        ^type int
            #                 ^type Iterator[str]

        for initial, batch in groupby(self.flavours(), key=lambda flavour: flavour[0]):
            initial
            #^type str

    def test_local_groupby(self):
        for name, what in local_groupby(self, lambda it: it.name):
            #^type str
            #     ^type Model("bakery.bread")
            pass

    def test_odoo_groupby(self):
        for name, what in odoo_groupby(self, lambda it: it.name):
            #^type str
            #     ^type Model("bakery.bread")
            pass

    def test_module_members(self):
        import os.path
        blob = os.path.join('bakery', 'bread')
        #^type str
        #                  ^complete join
        where = os.path
        #^type Module("os.path")

    def pairs(self) -> list[tuple[str, int]]:
        return []

    def test_containers(self):
        mapping = dict(self.pairs())
        #^type dict[str, int]
        frozen = tuple(self.flavours())
        #^type tuple[str]
        first = next(flavour for flavour in self.flavours())
        #^type str
        empty = dict()
        #^type dict

    def test_generic_hovers(self):
        import os.path
        where = os.path
        #       ^hover (module) os
        #          ^hover (module) os.path
        day = self.baked_on()
        year = day.year
        #      ^hover (variable) day: date
        #          ^hover (variable) year: int
        label = str(123)
        #       ^hover (class) str(object: object = ...) +1 overload
        blank = str()
        #          ^hover (class) str(object: object = ...) +1 overload
        ordered = sorted()
        #                ^complete key= reverse=
        found = self.search()
        #                   ^complete domain= offset= limit= order=
        picked = sorted(blan)
        #                   ^complete blank blank_re
        total = len(self.flavours())
        #       ^hover (function) def len(obj: Sized) -> int
        flavours = self.flavours()
        first = flavours.pop()
        #                ^hover (method) def pop(index: SupportsIndex = ...) -> _T


def knead_at_module_level(dough):
    def stretch(folds, resting=5):
        return folds

    return stretch(dough)
    #      ^hover (function) def stretch(folds, resting = ...) -> ...
