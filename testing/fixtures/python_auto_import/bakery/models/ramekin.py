import collections.abc
from odoo import models

#^import

class Ramekin(models.Model):
    _name = 'bakery.ramekin'

    def fill(self):
        return abc.ABCM
        #              ^cursor
