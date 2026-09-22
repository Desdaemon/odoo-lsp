import datetime as clock
import os.path

from odoo import models


class Loaf(models.Model):
    _name = 'bakery.loaf'

    def crust(self):
        return os.path.join()

    def slice(self):
        return clock.date()

    def zest(self):
        return str.split()

    def peel(self):
        return str()


def knead(dough, minutes=10):
    return dough


def proof():
    return knead()
