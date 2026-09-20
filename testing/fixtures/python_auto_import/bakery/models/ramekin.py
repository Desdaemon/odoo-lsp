import collections.abc
from odoo import models


class Ramekin(models.Model):
    _name = 'bakery.ramekin'

    def fill(self):
        return abc.ABCM
