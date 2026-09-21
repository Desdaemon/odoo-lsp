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
        tally = Counter()
        #^type Counter
        ordered = sorted(self.flavours())
        #^type list[str]
        by_length = sorted(self.flavours(), key=len)
        #^type list[str]

    def test_odoo_sources(self):
        price = format_amount(3)
        #^type str
        delivery = next_workday(self.baked_on())
        #^type date
        collector = Collector('sourdough')
        #^type Collector
        held = collector.flush()
        #^type str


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
