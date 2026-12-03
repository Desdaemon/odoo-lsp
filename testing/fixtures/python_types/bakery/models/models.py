from collections import defaultdict

from odoo import models, fields


class Bread(models.Model):
    _name = 'bakery.bread'

    def _test(self):
        items = {item: item for item in self}
        #^type dict[Model("bakery.bread"), Model("bakery.bread")]

        foobar = {'a': self, 'b': 123}
        #^type DictBag([("a", Model("bakery.bread")), ("b", int)])

        aaaa = foobar['a']
        #^type Model("bakery.bread")

        bbbb = foobar['b']
        #^type int

        return foobar

    def identity(self, what):
        return {'c': what}

    def _test_return(self):
        foobar = self._test()
        aaaa = foobar['a']
        #^type Model("bakery.bread")
        bbbb = foobar['b']
        #^type int

        baz = self.identity(self)
        cccc = baz['c']
        #^type Model("bakery.bread")

    def test_variable_append(self):
        foo = []
        #^type list
        for _ in range(123):
            foo.append(self)
        foo
        #^type list[Model("bakery.bread")]

    def test_dictkey_append(self):
        foo = self.identity([])
        foo['c'].append(self)
        cccc = foo['c']
        #^type list[Model("bakery.bread")]
        elem = cccc[12]
        #^type Model("bakery.bread")

    def test_dict_set(self):
        foobar = {}
        foobar['a'] = self
        aaaa = foobar['a']
        #^type Model("bakery.bread")
        foobar['b'] = nonexistent
        foobar
        #^type dict[str, Model("bakery.bread")]

    def test_dict_literal_keys(self):
        empty = {}
        #^type dict[Value, Value]
        counted = {self: 123}
        #^type dict[Model("bakery.bread"), int]
        numbered = {1: 'a'}
        #^type dict[int, str]
        spelled = {'a': 123, self: self}
        #^type DictBag([("a", int), (Model("bakery.bread"), Model("bakery.bread"))])

    def test_dict_set_by_key_type(self):
        foobar = {}
        foobar[self] = 123
        foobar
        #^type dict[Model("bakery.bread"), int]
        keyed = foobar[self]
        #^type int

    def test_dict_setdefault(self):
        foobar = {}
        returned = foobar.setdefault(self, 123)
        foobar
        #^type dict[Model("bakery.bread"), int]
        returned
        #^type int

        spelled = {'a': self}
        spelled.setdefault('b', 123)
        bbbb = spelled['b']
        #^type int
        spelled[self] = 456
        keyed = spelled[self]
        #^type int

    def test_dict_update(self):
        foobar = {}
        foobar.update({'a': self})
        aaaa = foobar['a']
        #^type Model("bakery.bread")
        foobar
        #^type dict[str, Model("bakery.bread")]

    def test_sanity(self):
        foobar = ['what']
        #^type list[str]
        self._fields
             #^type dict[str, Field]
        self._fields['name'].string
                             #^type None

    def test_builtins(self):
        for aaaa, bbbb in enumerate(self):
            aaaa
            #^type int
            bbbb
            #^type Model("bakery.bread")

        ints = [1, 2, 3]
        for aaaa, bbbb in zip(self, ints):
            aaaa
            #^type Model("bakery.bread")
            bbbb
            #^type int
        
        what = [
            123 for
            cccc,
            #^type Model("bakery.bread")
            dddd
            #^type int
            in zip(self, ints)
        ]

    def _identity_tuple(self, obj):
        return self, obj

    def _test_tuple(self):
        foo, bar = self._identity_tuple(123)
        #^type Model("bakery.bread")
        bar
        #^type int

    def test_subscript(self):
        foobar = {'abcde': 123, 'fool': 234}
        foobar['']
        #      ^complete abcde fool
        foobar['f']
        #        ^complete fool

    def test_update(self):
        foobar = {'abc': 123}
        abc = foobar['abc']
        #^type int
        foobar['abc'] = True
        abc = foobar['abc']
        #^type bool

        foobar.update({'abc': 'some string'})
        abc = foobar['abc']
        #^type str

        foobar.update(abc=123)
        abc = foobar['abc']
        #^type int

        another = {'ddd': 123}
        foobar.update(**another)
        ddd = foobar['ddd']
        #^type int

        nested = {'ddd': 'another string'}
        foobar.update({'cake': 123, **nested})
        cake = foobar['cake']
        #^type int
        ddd = foobar['ddd']
        #^type str

    def test_misc(self):
        foo = [self.env.ref('bakery.baba')]
        #^type list[Model("bakery.bread")]

        for aaa, bbb in self:
            #^type Model("bakery.bread")
            bbb
            #^type Model("bakery.bread")

    def _make_dict(self, food=123):
        return {'food': food}

    def test_default_arguments(self):
        what = self._make_dict(food='asd')
        food = what['food']
        #^type str


class Wine(models.Model):
    _name = 'bakery.wine'

    name = fields.Char()
    make = fields.Char()
    value = fields.Float()

    def _test_read_group(self):
        domain = []
        for name, make, value in self._read_group(domain, ['name', 'make'], ['value:sum']):
            #^type str
            make
            #^type str
            value
            #^type float

        for name, make, value in self._read_group(domain=domain, groupby=['name', 'make'], aggregates=['value:sum']):
            #^type str
            make
            #^type str
            value
            #^type float

    def _test_read_group_aggregates(self):
        for group, count, average, names, bunch in self._read_group(
            [], ['id'], ['__count', 'value:avg', 'name:array_agg', 'value:recordset']
        ):
            group
            #^type Model("bakery.wine")
            count
            #^type int
            average
            #^type float
            names
            #^type list[str]
            bunch
            #^type Model("bakery.wine")

    def _test_read_group_unknown(self):
        for total, in self._read_group([], [], ['value:stddev']):
            total
            #^type Value

    def _test_read_group_alias(self):
        self.read_group([], ['total:sum(value)'], ['name'])
        self.read_group([], ['total:sum(bogus)'], ['name'])
        #                               ^diag Model `bakery.wine` has no field `bogus`

    def _test_mapped(self):
        foo = self.mapped('make')
        #^type list[str]

        bar = self.mapped(lambda obj: obj)
        #^type Model("bakery.wine")

    def test_grouped(self):
        for name, records in self.grouped('name').items():
            #^type str
            records
            #^type Model("bakery.wine")
        for (some, thing), _records in self.grouped(lambda mov: (mov.name, mov.value)).items():
            #^type str
            thing
            #^type float

    def test_read(self):
        what = self.read(['name', 'make'])
        #^type list[DictBag([("name", str), ("make", str)])]
        name = what[0].get('name', None)
        #^type str

    def test_defaultdict(self):
        by_name = defaultdict(list)
        #^type dict[Value, list]
        counts = defaultdict(int)
        #^type dict[Value, int]
        labels = defaultdict(str)
        #^type dict[Value, str]
        records = defaultdict(lambda: self)
        #^type dict[Value, Model("bakery.wine")]
