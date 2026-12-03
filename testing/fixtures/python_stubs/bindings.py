import json
from collections import Counter

jam_level = 3
jam_l
#    ^complete jam_level


def spread_jam(jam_count, jam_jar=None):
    jam_batch = jam_count
    jam_l
    #    ^complete jam_later jam_level
    jam_c
    #    ^complete jam_count
    jam_b
    #    ^complete jam_batch
    jam_j
    #    ^complete jam_jar
    jso
    #  ^complete json
    Counte
    #     ^complete Counter


class Jar:
    jam_l
    #    ^complete jam_level


jam_later = 1



def knead_dough(dough_mass):
    def fold_dough(fold_count):
        fold_total = fold_count * 2
        fold_
        #    ^complete fold_count fold_dough fold_total
        dough_
        #     ^complete dough_mass

    fold_
    #    ^complete fold_dough
    fold_dough(1)
    #  ^def bindings.py:35:9

    def sorted(items):
        return items

    sorted([1])
    #  ^hover (function) def sorted(items) -> ...


spread_jam(1)
#  ^def bindings.py:9:5
#  ^hover (function) def spread_jam(jam_count, jam_jar = ...) -> ...
Jar()
#^def bindings.py:25:7


def jar_factory():
    class Lid:
        pass

    Lid()
    # ^def bindings.py:62:11
    # ^hover (class) Lid()

    def seal(lid, tight=True):
        return lid

    seal(Lid())
    #  ^hover (function) def seal(lid, tight = ...) -> ...


class Crock:
    def __init__(self, depth):
        self.depth = depth


Crock(1)
#^hover (class) Crock(depth)


def crock_factory():
    class Crock2(Crock):
        Croc
        #   ^complete Crock Crock2


def decorated_factory():
    import functools

    @functools.cache
    def memoized(depth, wide=False):
        return depth

    memoized(1)
    #  ^hover (function) def memoized(depth, wide = ...) -> ...
    #  ^def bindings.py:95:9


def bagging(sacks):
    tally = Counter(sacks)
    counted = tally.most_common()
    #^hover (variable) counted: list[tuple[Value, int]]
    mapped = dict.fromkeys(sacks)
    #^hover (variable) mapped: dict
    grouped = {}.copy()
    #^hover (variable) grouped: dict
