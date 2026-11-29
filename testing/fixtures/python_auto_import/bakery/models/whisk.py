import collections as coll

from odoo import models


class Whisk(models.Model):
    _name = 'bakery.whisk'

    def whip(self):
        return coll.Order
        #                ^cursor
